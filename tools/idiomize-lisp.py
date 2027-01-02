#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""idiomize-lisp.py - comment-preserving, quote/quasiquote-aware Common Lisp C-ism bulk rewriter.

Converts accumulated C-isms into idiomatic Common Lisp:
  1. if-progn->when      : (if test (progn b...)) / (if test (progn b...) nil) -> (when test b...)
  2. if-not-progn->unless: (if (not test) (progn b...)) / (if test nil (progn b...)) -> (unless test b...)
  3. nested-if->cond     : (if c1 b1 (if c2 b2 ...)) -> (cond (c1 b1...) (c2 b2...) ... [(t else...)])
  4. or-eq->case         : (if (or (eq/eql/= v k1) ...) ...) and cond chains on same symbol v -> (case v ...)
  5. --single-if (opt-in): single-armed (if test b) / (if test b nil) -> (when test b),
                           (if test nil b) -> (unless test b), (if (not test) b [nil]) -> (unless test b)

Guardrails:
  - Never rewrites inside 'quoted data, (quote ...), `quasiquoted templates, or #(...) vector literals.
  - Skips **/gen/*.lisp, build/, and .git/ automatically.
  - Lossless span-based parser handles ; line comments, nested #| ... |# block comments,
    strings with escapes, |symbol| and \\ escapes, #\\( / #\\) / #\\Space char literals,
    #+ / #- reader conditionals, #'fn, #x/#b/#o/#Nr radix literals, dotted pairs.
  - Never drops or corrupts comments: refuses a rewrite if a comment lies in a structural
    gap that cannot be cleanly preserved, and re-parses every rewritten file to assert
    exact comment preservation and balanced syntax before writing or reporting.
"""

from __future__ import annotations

import argparse
import difflib
import os
import re
import sys
from collections import Counter, defaultdict
from dataclasses import dataclass, field
from typing import List, Optional, Tuple


# ---------------------------------------------------------------------------
# Lossless Common Lisp CST / Span Parser
# ---------------------------------------------------------------------------

@dataclass
class Comment:
    start: int
    end: int
    text: str


@dataclass
class Node:
    kind: str  # 'list', 'atom', 'string', 'char', 'quote', 'quasiquote', 'unquote', 'unquote_splice', 'fn', 'vector', 'cond_read', 'reader'
    start: int
    end: int
    text: str = ""
    children: List["Node"] = field(default_factory=list)
    dotted: bool = False
    prefix: str = ""

    def sym(self) -> Optional[str]:
        """Lowercased symbol name if this node is a plain unescaped symbol atom, else None."""
        if self.kind != "atom":
            return None
        t = self.text
        if not t or t.startswith("|") or "\\" in t or t.startswith(":"):
            return None
        if is_number_token(t):
            return None
        return t.lower()

    def is_nil(self) -> bool:
        if self.kind == "atom" and self.text.lower() == "nil":
            return True
        return self.kind == "list" and len(self.children) == 0 and not self.dotted

    def is_t(self) -> bool:
        return self.kind == "atom" and self.text.lower() == "t"

    def is_proper_list(self) -> bool:
        return self.kind == "list" and not self.dotted


_INT_RE = re.compile(r"^[+-]?[0-9]+\.?$")
_RADIX_RE = re.compile(r"^#(?:[xX][+-]?[0-9a-fA-F]+|[bB][+-]?[01]+|[oO][+-]?[0-7]+|[0-9]+[rR][+-]?[0-9a-zA-Z]+)$")
_FLOAT_RE = re.compile(r"^[+-]?(?:[0-9]+\.[0-9]*(?:[eEsSfFdDlL][+-]?[0-9]+)?|\.[0-9]+(?:[eEsSfFdDlL][+-]?[0-9]+)?|[0-9]+[eEsSfFdDlL][+-]?[0-9]+)$")
_RATIO_RE = re.compile(r"^[+-]?[0-9]+/[0-9]+$")


def is_number_token(t: str) -> bool:
    return bool(_INT_RE.match(t) or _RADIX_RE.match(t) or _FLOAT_RE.match(t) or _RATIO_RE.match(t))


def is_integer_token(t: str) -> bool:
    return bool(_INT_RE.match(t) or _RADIX_RE.match(t))


class ParseError(Exception):
    pass


DELIMS = set(" \t\r\n\f\v()\"';`,")


class LispParser:
    def __init__(self, src: str):
        self.src = src
        self.n = len(src)
        self.pos = 0
        self.comments: List[Comment] = []

    def skip_ws_and_comments(self) -> None:
        src, n = self.src, self.n
        while self.pos < n:
            c = src[self.pos]
            if c in " \t\r\n\f\v":
                self.pos += 1
            elif c == ";":
                start = self.pos
                while self.pos < n and src[self.pos] != "\n":
                    self.pos += 1
                self.comments.append(Comment(start, self.pos, src[start:self.pos]))
            elif c == "#" and self.pos + 1 < n and src[self.pos + 1] == "|":
                start = self.pos
                self.pos += 2
                depth = 1
                while self.pos < n and depth > 0:
                    if src[self.pos] == "#" and self.pos + 1 < n and src[self.pos + 1] == "|":
                        depth += 1
                        self.pos += 2
                    elif src[self.pos] == "|" and self.pos + 1 < n and src[self.pos + 1] == "#":
                        depth -= 1
                        self.pos += 2
                    else:
                        self.pos += 1
                if depth != 0:
                    raise ParseError(f"Unterminated #| comment at {start}")
                self.comments.append(Comment(start, self.pos, src[start:self.pos]))
            else:
                break

    def parse_all(self) -> List[Node]:
        forms: List[Node] = []
        while True:
            self.skip_ws_and_comments()
            if self.pos >= self.n:
                break
            forms.append(self.parse_form())
        return forms

    def parse_form(self) -> Node:
        self.skip_ws_and_comments()
        if self.pos >= self.n:
            raise ParseError("Unexpected EOF")
        src, n = self.src, self.n
        start = self.pos
        c = src[self.pos]

        if c == "(":
            return self.parse_list()
        if c == ")":
            raise ParseError(f"Unexpected ')' at {start}")
        if c == '"':
            return self.parse_string()
        if c == "'":
            self.pos += 1
            inner = self.parse_form()
            return Node("quote", start, inner.end, src[start:inner.end], [inner], prefix="'")
        if c == "`":
            self.pos += 1
            inner = self.parse_form()
            return Node("quasiquote", start, inner.end, src[start:inner.end], [inner], prefix="`")
        if c == ",":
            self.pos += 1
            if self.pos < n and src[self.pos] in "@.":
                pref = src[start:self.pos + 1]
                self.pos += 1
                kind = "unquote_splice"
            else:
                pref = ","
                kind = "unquote"
            inner = self.parse_form()
            return Node(kind, start, inner.end, src[start:inner.end], [inner], prefix=pref)
        if c == "#":
            return self.parse_dispatch()
        return self.parse_atom()

    def parse_list(self) -> Node:
        start = self.pos
        self.pos += 1
        children: List[Node] = []
        dotted = False
        while True:
            self.skip_ws_and_comments()
            if self.pos >= self.n:
                raise ParseError(f"Unterminated '(' at {start}")
            if self.src[self.pos] == ")":
                self.pos += 1
                return Node("list", start, self.pos, self.src[start:self.pos], children, dotted=dotted)
            item = self.parse_form()
            if item.kind == "atom" and item.text == ".":
                dotted = True
                cdr = self.parse_form()
                children.append(cdr)
                self.skip_ws_and_comments()
                if self.pos >= self.n or self.src[self.pos] != ")":
                    raise ParseError(f"Expected ')' after dotted cdr at {self.pos}")
                self.pos += 1
                return Node("list", start, self.pos, self.src[start:self.pos], children, dotted=True)
            children.append(item)

    def parse_string(self) -> Node:
        start = self.pos
        self.pos += 1
        src, n = self.src, self.n
        while self.pos < n:
            c = src[self.pos]
            if c == "\\":
                self.pos += 2
            elif c == '"':
                self.pos += 1
                return Node("string", start, self.pos, src[start:self.pos])
            else:
                self.pos += 1
        raise ParseError(f"Unterminated string at {start}")

    def parse_dispatch(self) -> Node:
        src, n = self.src, self.n
        start = self.pos
        self.pos += 1
        digits_start = self.pos
        while self.pos < n and src[self.pos].isdigit():
            self.pos += 1
        has_digits = self.pos > digits_start
        if self.pos >= n:
            raise ParseError(f"Unexpected EOF after '#' at {start}")
        d = src[self.pos]

        if d == "\\":
            self.pos += 1
            if self.pos >= n:
                raise ParseError(f"Unexpected EOF after '#\\' at {start}")
            first = src[self.pos]
            self.pos += 1
            if first.isalpha():
                while self.pos < n and src[self.pos] not in DELIMS:
                    self.pos += 1
            return Node("char", start, self.pos, src[start:self.pos])

        if d == "'":
            self.pos += 1
            inner = self.parse_form()
            return Node("fn", start, inner.end, src[start:inner.end], [inner], prefix="#'")

        if d == "(":
            lst = self.parse_list()
            return Node("vector", start, lst.end, src[start:lst.end], lst.children, prefix=src[start:lst.start])

        if d in "+-":
            self.pos += 1
            feat = self.parse_form()
            guarded = self.parse_form()
            return Node("cond_read", start, guarded.end, src[start:guarded.end], [feat, guarded], prefix=f"#{d}")

        if d in "xXbBoOrR":
            self.pos += 1
            while self.pos < n and src[self.pos] not in DELIMS:
                self.pos += 1
            return Node("atom", start, self.pos, src[start:self.pos])

        if d == ":":
            self.pos += 1
            sym = self.parse_atom()
            return Node("atom", start, sym.end, src[start:sym.end])

        if d == "*":
            self.pos += 1
            while self.pos < n and src[self.pos] in "01":
                self.pos += 1
            return Node("atom", start, self.pos, src[start:self.pos])

        if d in "pPsScCaA.":
            self.pos += 1
            inner = self.parse_form()
            return Node("reader", start, inner.end, src[start:inner.end], [inner], prefix=src[start:inner.start])

        if d == "=" and has_digits:
            self.pos += 1
            inner = self.parse_form()
            return Node("reader", start, inner.end, src[start:inner.end], [inner], prefix=src[start:inner.start])

        if d == "#" and has_digits:
            self.pos += 1
            return Node("atom", start, self.pos, src[start:self.pos])

        self.pos += 1
        while self.pos < n and src[self.pos] not in DELIMS:
            self.pos += 1
        return Node("reader", start, self.pos, src[start:self.pos])

    def parse_atom(self) -> Node:
        src, n = self.src, self.n
        start = self.pos
        while self.pos < n:
            c = src[self.pos]
            if c == "\\":
                self.pos += 2
            elif c == "|":
                self.pos += 1
                while self.pos < n:
                    if src[self.pos] == "\\":
                        self.pos += 2
                    elif src[self.pos] == "|":
                        self.pos += 1
                        break
                    else:
                        self.pos += 1
            elif c in DELIMS:
                break
            else:
                self.pos += 1
        return Node("atom", start, self.pos, src[start:self.pos])


# ---------------------------------------------------------------------------
# Helpers: spans, comments, indentation, key extraction
# ---------------------------------------------------------------------------

def line_col(src: str, pos: int) -> int:
    nl = src.rfind("\n", 0, pos)
    return pos if nl == -1 else pos - nl - 1


def _ends_in_string(line: str, in_str: bool) -> bool:
    i = 0
    n = len(line)
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
        else:
            if c == ";":
                break
            if c == "#" and i + 1 < n and line[i + 1] == "\\":
                i += 3
                continue
            if c == '"':
                in_str = True
        i += 1
    return in_str


def reindent_block(text: str, old_col: int, new_col: int) -> str:
    """Shift continuation lines of TEXT by (new_col - old_col), never altering inside multi-line strings."""
    delta = new_col - old_col
    if delta == 0 or "\n" not in text:
        return text
    lines = text.split("\n")
    out = [lines[0]]
    in_str = _ends_in_string(lines[0], False)
    for ln in lines[1:]:
        if in_str:
            out.append(ln)
        elif not ln.strip():
            out.append("")
        elif delta > 0:
            out.append(" " * delta + ln)
        else:
            lead = len(ln) - len(ln.lstrip(" "))
            out.append(ln[min(lead, -delta):])
        in_str = _ends_in_string(ln, in_str)
    return "\n".join(out)


def has_unowned_comments(
    outer_start: int,
    outer_end: int,
    kept_nodes: List[Node],
    comments: List[Comment],
) -> bool:
    """Return True if any comment lies inside [outer_start, outer_end) outside every kept node's span."""
    for cm in comments:
        if cm.end <= outer_start:
            continue
        if cm.start >= outer_end:
            break
        if not any(k.start <= cm.start and cm.end <= k.end for k in kept_nodes):
            return True
    return False


def unwrap_progn(node: Node, comments: List[Comment]) -> Tuple[List[Node], bool]:
    if (
        node.is_proper_list()
        and len(node.children) >= 2
        and node.children[0].sym() == "progn"
    ):
        body = node.children[1:]
        if not has_unowned_comments(node.start, node.end, body, comments):
            return body, True
    return [node], False


def is_simple_var(node: Node) -> Optional[str]:
    s = node.sym()
    if s is None or s in ("t", "nil"):
        return None
    return s


@dataclass
class CaseKey:
    norm_id: str
    render: str
    kind: str         # 'int', 'sym', 'kw', 'char'
    needs_list: bool  # True for t / otherwise / nil which MUST be wrapped as (t)/(nil)/(otherwise)


def parse_lisp_int(t: str) -> Optional[int]:
    try:
        if t.startswith("#"):
            low = t.lower()
            if low.startswith("#x"):
                return int(low[2:], 16)
            if low.startswith("#b"):
                return int(low[2:], 2)
            if low.startswith("#o"):
                return int(low[2:], 8)
            m = re.match(r"^#([0-9]+)r(.+)$", low)
            if m:
                return int(m.group(2), int(m.group(1)))
            return None
        if t.endswith("."):
            return int(t[:-1], 10)
        return int(t, 10)
    except ValueError:
        return None


def extract_const_key(node: Node, op: str) -> Optional[CaseKey]:
    """Extract a CASE-compatible constant key from NODE under comparator OP ('eq', 'eql', '=')."""
    if node.kind == "atom" and is_integer_token(node.text):
        val = parse_lisp_int(node.text)
        if val is None:
            return None
        return CaseKey(f"int:{val}", node.text, "int", False)

    if op == "=":
        return None  # '=' on non-integer (e.g. float) is NOT equivalent to CASE's EQL

    if node.kind == "atom" and node.text.startswith(":") and len(node.text) > 1:
        return CaseKey(f"kw:{node.text.lower()}", node.text, "kw", False)

    if node.kind == "char":
        if op != "eql":
            return None
        return CaseKey(f"char:{node.text}", node.text, "char", False)

    sym_node: Optional[Node] = None
    if node.kind == "quote" and len(node.children) == 1:
        sym_node = node.children[0]
    elif (
        node.is_proper_list()
        and len(node.children) == 2
        and node.children[0].sym() == "quote"
    ):
        sym_node = node.children[1]

    if sym_node is not None and sym_node.kind == "atom" and not is_number_token(sym_node.text):
        raw = sym_node.text
        low = raw.lower()
        return CaseKey(f"sym:{low}", raw, "kw" if raw.startswith(":") else "sym", low in ("t", "otherwise", "nil"))

    if node.is_nil() and node.kind == "atom":
        return CaseKey("sym:nil", "nil", "sym", True)
    if node.is_t():
        return CaseKey("sym:t", "t", "sym", True)

    return None


def match_eq_test(node: Node, comments: List[Comment]) -> Optional[Tuple[str, Node, List[CaseKey], str]]:
    if not node.is_proper_list() or len(node.children) < 2:
        return None
    head = node.children[0].sym()
    if head in ("eq", "eql", "="):
        if len(node.children) != 3:
            return None
        if has_unowned_comments(node.start, node.end, [], comments):
            return None
        a, b = node.children[1], node.children[2]
        va, kb = is_simple_var(a), extract_const_key(b, head)
        if va is not None and kb is not None:
            return (va, a, [kb], kb.kind)
        vb, ka = is_simple_var(b), extract_const_key(a, head)
        if vb is not None and ka is not None:
            return (vb, b, [ka], ka.kind)
        return None

    if head == "or" and len(node.children) >= 3:
        if has_unowned_comments(node.start, node.end, [], comments):
            return None
        var_norm: Optional[str] = None
        var_node: Optional[Node] = None
        keys: List[CaseKey] = []
        seen_ids = set()
        for sub in node.children[1:]:
            m = match_eq_test(sub, comments)
            if m is None:
                return None
            vn, vnode, sub_keys, _ = m
            if var_norm is None:
                var_norm, var_node = vn, vnode
            elif vn != var_norm:
                return None
            for k in sub_keys:
                if k.norm_id in seen_ids:
                    return None
                seen_ids.add(k.norm_id)
                keys.append(k)
        assert var_norm is not None and var_node is not None
        return (var_norm, var_node, keys, "int" if all(k.kind == "int" for k in keys) else "sym")

    return None


# ---------------------------------------------------------------------------
# Rewriter Engine
# ---------------------------------------------------------------------------

class IdiomRewriter:
    def __init__(
        self,
        src: str,
        comments: List[Comment],
        enabled_rules: Optional[set] = None,
        allow_sym_case: bool = True,
        single_if: bool = False,
    ):
        self.src = src
        self.comments = comments
        self.enabled = enabled_rules or {
            "if-progn->when",
            "if-not-progn->unless",
            "nested-if->cond",
            "or-eq->case",
        }
        self.allow_sym_case = allow_sym_case
        self.single_if = single_if
        self.stats: Counter = Counter()
        self.extra_stats: Counter = Counter()

    def render_node(self, node: Node, target_col: int) -> str:
        raw = self.rewrite_subtree(node)
        old_col = line_col(self.src, node.start)
        return reindent_block(raw, old_col, target_col)

    def rewrite_subtree(self, node: Node, in_quote: bool = False, in_quasiquote: bool = False) -> str:
        if in_quote or in_quasiquote:
            self._count_skipped_in_quote(node, "skipped_quote" if in_quote else "skipped_quasiquote")
            return self.src[node.start:node.end]

        if node.kind == "quote":
            self._count_skipped_in_quote(node.children[0], "skipped_quote")
            return self.src[node.start:node.end]

        if node.kind == "quasiquote":
            self._count_skipped_in_quote(node.children[0], "skipped_quasiquote")
            return self.src[node.start:node.end]

        if node.kind == "vector":
            self._count_skipped_in_quote(node, "skipped_vector")
            return self.src[node.start:node.end]

        if node.kind in ("atom", "string", "char", "fn"):
            return self.src[node.start:node.end]

        if node.kind in ("cond_read", "reader", "unquote", "unquote_splice"):
            if node.kind == "cond_read" and len(node.children) == 2:
                guarded = node.children[1]
                new_g = self.rewrite_subtree(guarded)
                if new_g == self.src[guarded.start:guarded.end]:
                    return self.src[node.start:node.end]
                return self.src[node.start:guarded.start] + new_g + self.src[guarded.end:node.end]
            return self.src[node.start:node.end]

        if not node.is_proper_list() or len(node.children) == 0:
            return self.src[node.start:node.end]

        head = node.children[0].sym()
        if head in (
            "quote",
            "declare",
            "defpackage",
            "in-package",
            # Declarative data-body def* forms whose bodies are stored/analyzed symbolically
            "deflane",
            "defvec",
            "definsn",
            "defsemantics",
            "deffp",
            "defop",
            "defrule",
            "deftile",
            "defpat",
        ):
            if head == "quote":
                for ch in node.children[1:]:
                    self._count_skipped_in_quote(ch, "skipped_quote")
            return self.src[node.start:node.end]

        self._record_extra_stats(node, head)

        if head == "if":
            res = self._try_rewrite_if(node)
            if res is not None:
                return res
        elif head == "cond":
            res = self._try_rewrite_cond_to_case(node)
            if res is not None:
                return res

        # Form-aware recursion: never treat clause lists, CASE keys, binding specs, or lambda-lists as calls
        return self._rewrite_form_children(node, head)

    def _rewrite_selected_children(self, node: Node, rewriters: List[Tuple[Node, str]]) -> str:
        """Splice (child_node, new_text) pairs into NODE's span preserving exact whitespace & comments."""
        pieces: List[str] = []
        cursor = node.start
        changed = False
        for ch, new_ch in rewriters:
            if new_ch != self.src[ch.start:ch.end]:
                changed = True
                pieces.append(self.src[cursor:ch.start])
                pieces.append(new_ch)
                cursor = ch.end
        if not changed:
            return self.src[node.start:node.end]
        pieces.append(self.src[cursor:node.end])
        return "".join(pieces)

    def _rewrite_children_range(self, node: Node, start_idx: int) -> str:
        """Rewrite node.children[start_idx:] as expression forms, leaving earlier children untouched."""
        if not node.is_proper_list() or start_idx >= len(node.children):
            return self.src[node.start:node.end]
        pairs = [(ch, self.rewrite_subtree(ch)) for ch in node.children[start_idx:]]
        return self._rewrite_selected_children(node, pairs)

    def _rewrite_binding_list(self, blist: Node) -> str:
        """Rewrite init/step forms inside a LET/LET*/DO/DO* binding list without treating bindings as calls."""
        if not blist.is_proper_list():
            return self.src[blist.start:blist.end]
        pairs: List[Tuple[Node, str]] = []
        for b in blist.children:
            if b.is_proper_list() and len(b.children) >= 2:
                pairs.append((b, self._rewrite_children_range(b, 1)))
        return self._rewrite_selected_children(blist, pairs)

    def _rewrite_local_fdefs(self, defs: Node) -> str:
        """Rewrite bodies inside FLET/LABELS/MACROLET definition lists, skipping names and lambda-lists."""
        if not defs.is_proper_list():
            return self.src[defs.start:defs.end]
        pairs: List[Tuple[Node, str]] = []
        for d in defs.children:
            if d.is_proper_list() and len(d.children) >= 3:
                pairs.append((d, self._rewrite_children_range(d, 2)))
        return self._rewrite_selected_children(defs, pairs)

    def _rewrite_form_children(self, node: Node, head: Optional[str]) -> str:
        ch = node.children
        n = len(ch)

        # CASE / ECASE / CCASE / TYPECASE / ETYPECASE / CTYPECASE:
        # rewrite keyform ch[1] and each clause body cl.children[1:], NEVER cl.children[0] or cl itself
        if head in ("case", "ecase", "ccase", "typecase", "etypecase", "ctypecase") and n >= 2:
            pairs: List[Tuple[Node, str]] = [(ch[1], self.rewrite_subtree(ch[1]))]
            for cl in ch[2:]:
                if cl.is_proper_list() and len(cl.children) >= 2:
                    pairs.append((cl, self._rewrite_children_range(cl, 1)))
            return self._rewrite_selected_children(node, pairs)

        # COND: rewrite each element inside each clause list, NEVER matching a clause list itself as IF/COND
        if head == "cond" and n >= 2:
            pairs = []
            for cl in ch[1:]:
                if cl.is_proper_list() and len(cl.children) >= 1:
                    pairs.append((cl, self._rewrite_children_range(cl, 0)))
            return self._rewrite_selected_children(node, pairs)

        # LET / LET*: rewrite binding init-forms and body forms
        if head in ("let", "let*") and n >= 2:
            pairs = [(ch[1], self._rewrite_binding_list(ch[1]))]
            for body_f in ch[2:]:
                pairs.append((body_f, self.rewrite_subtree(body_f)))
            return self._rewrite_selected_children(node, pairs)

        # DO / DO*: binding init/step forms, end-test clause elements, and body
        if head in ("do", "do*") and n >= 3:
            pairs = [(ch[1], self._rewrite_binding_list(ch[1]))]
            if ch[2].is_proper_list():
                pairs.append((ch[2], self._rewrite_children_range(ch[2], 0)))
            for body_f in ch[3:]:
                pairs.append((body_f, self.rewrite_subtree(body_f)))
            return self._rewrite_selected_children(node, pairs)

        # FLET / LABELS / MACROLET: local fn bodies and outer body
        if head in ("flet", "labels", "macrolet") and n >= 2:
            pairs = [(ch[1], self._rewrite_local_fdefs(ch[1]))]
            for body_f in ch[2:]:
                pairs.append((body_f, self.rewrite_subtree(body_f)))
            return self._rewrite_selected_children(node, pairs)

        # LAMBDA: skip parameter list ch[1], rewrite body ch[2:]
        if head == "lambda" and n >= 2:
            return self._rewrite_children_range(node, 2)

        # DEFUN / DEFMACRO / DEFGENERIC: skip name & lambda-list ch[1..2], rewrite body ch[3:]
        if head in ("defun", "defmacro", "defgeneric") and n >= 3:
            return self._rewrite_children_range(node, 3)

        # MULTIPLE-VALUE-BIND / DESTRUCTURING-BIND: skip var-list ch[1], rewrite value & body ch[2:]
        if head in ("multiple-value-bind", "destructuring-bind") and n >= 3:
            return self._rewrite_children_range(node, 2)

        # DOTIMES / DOLIST: skip loop var in header ch[1], rewrite count/list/result & body
        if head in ("dotimes", "dolist") and n >= 2:
            pairs = []
            if ch[1].is_proper_list() and len(ch[1].children) >= 2:
                pairs.append((ch[1], self._rewrite_children_range(ch[1], 1)))
            for body_f in ch[2:]:
                pairs.append((body_f, self.rewrite_subtree(body_f)))
            return self._rewrite_selected_children(node, pairs)

        # DEFVAR / DEFPARAMETER / DEFCONSTANT: skip symbol name ch[1], rewrite init/doc ch[2:]
        if head in ("defvar", "defparameter", "defconstant") and n >= 2:
            return self._rewrite_children_range(node, 2)

        # DEFSTRUCT: skip struct name/options, only rewrite slot initforms if desired (conservative: skip)
        if head == "defstruct":
            return self.src[node.start:node.end]

        # TAGBODY: only rewrite list forms (never atom/integer jump tags)
        if head == "tagbody":
            pairs = [(c, self.rewrite_subtree(c)) for c in ch[1:] if c.is_proper_list()]
            return self._rewrite_selected_children(node, pairs)

        # Ordinary call / special form: rewrite all child expressions (skipping head atom ch[0] unless lambda)
        start_i = 0 if (n > 0 and ch[0].is_proper_list()) else 1
        return self._rewrite_children_range(node, start_i)

    def _count_skipped_in_quote(self, node: Node, bucket: str) -> None:
        if node.is_proper_list() and len(node.children) >= 3 and node.children[0].sym() == "if":
            self.stats[bucket] += 1
        for ch in node.children:
            self._count_skipped_in_quote(ch, bucket)

    def _record_extra_stats(self, node: Node, head: Optional[str]) -> None:
        n = len(node.children)
        if head == "=" and n == 3:
            a, b = node.children[1], node.children[2]
            if (a.kind == "atom" and a.text == "0") or (b.kind == "atom" and b.text == "0"):
                self.extra_stats["(= x 0)"] += 1
        elif head == ">" and n == 3 and node.children[2].kind == "atom" and node.children[2].text == "0":
            self.extra_stats["(> x 0)"] += 1
        elif head == "<" and n == 3 and node.children[2].kind == "atom" and node.children[2].text == "0":
            self.extra_stats["(< x 0)"] += 1
        elif head in ("eq", "eql") and n == 3 and (node.children[1].is_nil() or node.children[2].is_nil()):
            self.extra_stats["(eq/eql x nil)"] += 1
        elif head == "if" and n in (3, 4):
            then_n = node.children[2]
            else_n = node.children[3] if n == 4 else None
            if (else_n is None or else_n.is_nil()) and not (then_n.is_proper_list() and then_n.children and then_n.children[0].sym() == "progn"):
                self.extra_stats["single-branch (if c b [nil])"] += 1
            if else_n is not None and then_n.is_nil() and not (else_n.is_proper_list() and else_n.children and else_n.children[0].sym() == "progn"):
                self.extra_stats["single-branch (if c nil b)"] += 1

    def _try_rewrite_cond_to_case(self, node: Node) -> Optional[str]:
        if "or-eq->case" not in self.enabled:
            return None
        clauses = node.children[1:]
        if len(clauses) < 2:
            return None
        var_norm: Optional[str] = None
        var_node: Optional[Node] = None
        case_clauses: List[Tuple[Optional[List[CaseKey]], List[Node]]] = []
        seen_keys = set()
        kept_nodes: List[Node] = []
        num_key_clauses = 0
        has_or = False
        all_int = True

        for idx, cl in enumerate(clauses):
            if not cl.is_proper_list() or len(cl.children) < 2:
                return None
            test = cl.children[0]
            body = cl.children[1:]
            if test.is_t():
                if idx != len(clauses) - 1:
                    return None
                case_clauses.append((None, body))
                kept_nodes.extend(body)
                continue
            m = match_eq_test(test, self.comments)
            if m is None:
                return None
            vn, vnode, keys, kind = m
            if var_norm is None:
                var_norm, var_node = vn, vnode
            elif vn != var_norm:
                return None
            if len(keys) > 1:
                has_or = True
            if kind != "int":
                all_int = False
            for k in keys:
                if k.norm_id in seen_keys:
                    return None
                seen_keys.add(k.norm_id)
            num_key_clauses += 1
            case_clauses.append((keys, body))
            kept_nodes.extend(body)

        if (num_key_clauses < 2 and not has_or) or var_node is None:
            return None
        if not all_int and not self.allow_sym_case:
            return None
        kept_nodes.append(var_node)
        if has_unowned_comments(node.start, node.end, kept_nodes, self.comments):
            self.stats["skipped_comment"] += 1
            return None

        self.stats["or-eq->case:int" if all_int else "or-eq->case:sym"] += 1
        return self._format_case(node, var_node, case_clauses)

    def _try_rewrite_if(self, node: Node) -> Optional[str]:
        if len(node.children) not in (3, 4):
            return None
        test = node.children[1]
        then_n = node.children[2]
        else_n = node.children[3] if len(node.children) == 4 else None

        # A. Else-if chain (depth >= 2)
        if else_n is not None and else_n.is_proper_list() and else_n.children and else_n.children[0].sym() in ("if", "cond"):
            res = self._try_rewrite_if_chain(node)
            if res is not None:
                return res

        # B. Single-IF (if (or (eq x k1) (eq x k2) ...) then [else]) -> (case x ...)
        if "or-eq->case" in self.enabled and test.is_proper_list() and test.children and test.children[0].sym() == "or":
            m = match_eq_test(test, self.comments)
            if m is not None:
                _, var_node, keys, kind = m
                if kind == "int" or self.allow_sym_case:
                    then_body, _ = unwrap_progn(then_n, self.comments)
                    case_clauses: List[Tuple[Optional[List[CaseKey]], List[Node]]] = [(keys, then_body)]
                    kept = [var_node] + list(then_body)
                    if else_n is not None and not else_n.is_nil():
                        else_body, _ = unwrap_progn(else_n, self.comments)
                        case_clauses.append((None, else_body))
                        kept.extend(else_body)
                    if not has_unowned_comments(node.start, node.end, kept, self.comments):
                        self.stats["or-eq->case:int" if kind == "int" else "or-eq->case:sym"] += 1
                        return self._format_case(node, var_node, case_clauses)
                    self.stats["skipped_comment"] += 1

        # C. (if test nil (progn b...)) [or single b under --single-if] -> (unless test b...)
        if "if-not-progn->unless" in self.enabled and else_n is not None and then_n.is_nil() and not else_n.is_nil():
            body, was_progn = unwrap_progn(else_n, self.comments)
            if was_progn or self.single_if:
                kept = [test] + body
                if has_unowned_comments(node.start, node.end, kept, self.comments):
                    self.stats["skipped_comment"] += 1
                    return None
                self.stats["if-not-progn->unless" if was_progn else "single-if->unless"] += 1
                return self._format_when_unless(node, "unless", test, body)

        # D. (if test (progn b...) [nil]) [or single b under --single-if] -> (when/unless ...)
        if else_n is None or else_n.is_nil():
            body, was_progn = unwrap_progn(then_n, self.comments)
            if was_progn or (self.single_if and not then_n.is_nil()):
                if (
                    "if-not-progn->unless" in self.enabled
                    and test.is_proper_list()
                    and len(test.children) == 2
                    and test.children[0].sym() == "not"
                ):
                    inner_test = test.children[1]
                    kept = [inner_test] + body
                    if has_unowned_comments(node.start, node.end, kept, self.comments):
                        self.stats["skipped_comment"] += 1
                        return None
                    self.stats["if-not-progn->unless" if was_progn else "single-if->unless"] += 1
                    return self._format_when_unless(node, "unless", inner_test, body)
                if "if-progn->when" in self.enabled:
                    kept = [test] + body
                    if has_unowned_comments(node.start, node.end, kept, self.comments):
                        self.stats["skipped_comment"] += 1
                        return None
                    self.stats["if-progn->when" if was_progn else "single-if->when"] += 1
                    return self._format_when_unless(node, "when", test, body)

        return None

    def _try_rewrite_if_chain(self, node: Node) -> Optional[str]:
        clauses: List[Tuple[Optional[Node], List[Node]]] = []
        kept_nodes: List[Node] = []
        cur: Optional[Node] = node
        if_count = 0

        while cur is not None:
            if cur.is_proper_list() and len(cur.children) in (3, 4) and cur.children[0].sym() == "if":
                if_count += 1
                test = cur.children[1]
                then_body, _ = unwrap_progn(cur.children[2], self.comments)
                clauses.append((test, then_body))
                kept_nodes.append(test)
                kept_nodes.extend(then_body)
                cur = cur.children[3] if len(cur.children) == 4 else None
            elif cur.is_proper_list() and len(cur.children) >= 2 and cur.children[0].sym() == "cond":
                for cl in cur.children[1:]:
                    if not cl.is_proper_list() or len(cl.children) < 1:
                        return None
                    if len(cl.children) == 1:
                        clauses.append((cl.children[0], []))
                        kept_nodes.append(cl.children[0])
                    else:
                        t_expr = cl.children[0]
                        if t_expr.is_t():
                            clauses.append((None, cl.children[1:]))
                            kept_nodes.extend(cl.children[1:])
                        else:
                            clauses.append((t_expr, cl.children[1:]))
                            kept_nodes.append(t_expr)
                            kept_nodes.extend(cl.children[1:])
                cur = None
            else:
                if not cur.is_nil():
                    else_body, _ = unwrap_progn(cur, self.comments)
                    clauses.append((None, else_body))
                    kept_nodes.extend(else_body)
                cur = None

        if if_count < 2 and len(clauses) < 2:
            return None

        if "or-eq->case" in self.enabled:
            case_res = self._try_clauses_as_case(node, clauses)
            if case_res is not None:
                return case_res

        if "nested-if->cond" not in self.enabled:
            return None

        if has_unowned_comments(node.start, node.end, kept_nodes, self.comments):
            self.stats["skipped_comment"] += 1
            return None

        self.stats["nested-if->cond"] += 1
        return self._format_cond(node, clauses)

    def _try_clauses_as_case(
        self,
        outer: Node,
        clauses: List[Tuple[Optional[Node], List[Node]]],
    ) -> Optional[str]:
        var_norm: Optional[str] = None
        var_node: Optional[Node] = None
        case_clauses: List[Tuple[Optional[List[CaseKey]], List[Node]]] = []
        seen_keys = set()
        kept_nodes: List[Node] = []
        num_key_clauses = 0
        all_int = True

        for idx, (test, body) in enumerate(clauses):
            if test is None:
                if idx != len(clauses) - 1:
                    return None
                case_clauses.append((None, body))
                kept_nodes.extend(body)
                continue
            if not body:
                return None
            m = match_eq_test(test, self.comments)
            if m is None:
                return None
            vn, vnode, keys, kind = m
            if var_norm is None:
                var_norm, var_node = vn, vnode
            elif vn != var_norm:
                return None
            if kind != "int":
                all_int = False
            for k in keys:
                if k.norm_id in seen_keys:
                    return None
                seen_keys.add(k.norm_id)
            num_key_clauses += 1
            case_clauses.append((keys, body))
            kept_nodes.extend(body)

        if num_key_clauses < 2 or var_node is None:
            return None
        if not all_int and not self.allow_sym_case:
            return None
        kept_nodes.append(var_node)
        if has_unowned_comments(outer.start, outer.end, kept_nodes, self.comments):
            return None

        self.stats["or-eq->case:int" if all_int else "or-eq->case:sym"] += 1
        return self._format_case(outer, var_node, case_clauses)

    def _format_when_unless(self, outer: Node, kw: str, test: Node, body: List[Node]) -> str:
        col = line_col(self.src, outer.start)
        test_col = col + 1 + len(kw) + 1
        test_s = self.render_node(test, test_col)
        body_col = col + 2
        rendered_body = [self.render_node(b, body_col) for b in body]
        orig_text = self.src[outer.start:outer.end]
        orig_single = "\n" not in orig_text
        if orig_single and "\n" not in test_s and all("\n" not in b for b in rendered_body):
            one = f"({kw} {test_s} {' '.join(rendered_body)})"
            if col + len(one) <= 110 or len(one) <= len(orig_text):
                return one
        indent = " " * body_col
        lines = [f"({kw} {test_s}"]
        for b in rendered_body:
            lines.append(f"{indent}{b}")
        lines[-1] += ")"
        return "\n".join(lines)

    def _format_cond(self, outer: Node, clauses: List[Tuple[Optional[Node], List[Node]]]) -> str:
        col = line_col(self.src, outer.start)
        clause_col = col + 2
        indent = " " * clause_col
        lines: List[str] = []
        for idx, (test, body) in enumerate(clauses):
            t_col = clause_col + 1
            t_s = "t" if test is None else self.render_node(test, t_col)
            if not body:
                cl_str = f"({t_s})"
            else:
                b_col_inline = clause_col + 1 + len(t_s) + 1
                b_col_next = clause_col + 2
                if len(body) == 1 and "\n" not in t_s:
                    b_s_inline = self.render_node(body[0], b_col_inline)
                    if "\n" not in b_s_inline and clause_col + 2 + len(t_s) + 1 + len(b_s_inline) <= 110:
                        cl_str = f"({t_s} {b_s_inline})"
                    else:
                        b_s = self.render_node(body[0], b_col_next)
                        cl_str = f"({t_s}\n{' ' * b_col_next}{b_s})"
                else:
                    b_indent = " " * b_col_next
                    b_strs = [self.render_node(b, b_col_next) for b in body]
                    cl_str = f"({t_s}\n{b_indent}" + f"\n{b_indent}".join(b_strs) + ")"
            if idx == 0:
                lines.append(f"(cond\n{indent}{cl_str}")
            else:
                lines.append(f"{indent}{cl_str}")
        lines[-1] += ")"
        return "\n".join(lines)

    def _format_case(
        self,
        outer: Node,
        var_node: Node,
        clauses: List[Tuple[Optional[List[CaseKey]], List[Node]]],
    ) -> str:
        col = line_col(self.src, outer.start)
        var_s = self.render_node(var_node, col + 6)
        clause_col = col + 2
        indent = " " * clause_col
        lines = [f"(case {var_s}"]
        for keys, body in clauses:
            if keys is None:
                k_s = "t"
            elif len(keys) == 1 and not keys[0].needs_list:
                k_s = keys[0].render
            else:
                k_s = "(" + " ".join(k.render for k in keys) + ")"
            b_col_inline = clause_col + 1 + len(k_s) + 1
            b_col_next = clause_col + 2
            if len(body) == 1:
                b_s_inline = self.render_node(body[0], b_col_inline)
                if "\n" not in b_s_inline and clause_col + 2 + len(k_s) + 1 + len(b_s_inline) <= 110:
                    cl_str = f"({k_s} {b_s_inline})"
                else:
                    b_s = self.render_node(body[0], b_col_next)
                    cl_str = f"({k_s}\n{' ' * b_col_next}{b_s})"
            else:
                b_indent = " " * b_col_next
                b_strs = [self.render_node(b, b_col_next) for b in body]
                cl_str = f"({k_s}\n{b_indent}" + f"\n{b_indent}".join(b_strs) + ")"
            lines.append(f"{indent}{cl_str}")
        lines[-1] += ")"
        return "\n".join(lines)


def rewrite_source(
    src: str,
    enabled_rules: Optional[set] = None,
    allow_sym_case: bool = True,
    single_if: bool = False,
) -> Tuple[str, Counter, Counter]:
    parser = LispParser(src)
    forms = parser.parse_all()
    rw = IdiomRewriter(
        src,
        parser.comments,
        enabled_rules=enabled_rules,
        allow_sym_case=allow_sym_case,
        single_if=single_if,
    )
    pieces: List[str] = []
    cursor = 0
    changed = False
    for f in forms:
        new_f = rw.rewrite_subtree(f)
        if new_f != src[f.start:f.end]:
            changed = True
            pieces.append(src[cursor:f.start])
            pieces.append(new_f)
            cursor = f.end
    if not changed:
        return src, rw.stats, rw.extra_stats
    pieces.append(src[cursor:])
    out = "".join(pieces)

    verify_parser = LispParser(out)
    verify_parser.parse_all()
    orig_cm = [c.text for c in parser.comments]
    new_cm = [c.text for c in verify_parser.comments]
    if orig_cm != new_cm:
        raise RuntimeError(f"Comment mismatch after rewrite: {len(orig_cm)} vs {len(new_cm)}")
    return out, rw.stats, rw.extra_stats


# ---------------------------------------------------------------------------
# CLI Driver
# ---------------------------------------------------------------------------

def iter_lisp_files(paths: List[str], areas: Optional[List[str]] = None) -> List[Tuple[str, str]]:
    """Return list of (abs_path, rel_display_path) filtered by optional AREAS prefixes."""
    out: List[Tuple[str, str]] = []
    for root in paths:
        if os.path.isfile(root):
            out.append((root, root))
            continue
        for dirpath, dirnames, filenames in os.walk(root):
            dirnames[:] = sorted(
                d for d in dirnames
                if d not in (".git", "build", "gen", "__pycache__", "node_modules")
                and not d.startswith("build-")
            )
            for fn in sorted(filenames):
                if fn.endswith(".lisp"):
                    fp = os.path.join(dirpath, fn)
                    rel = os.path.relpath(fp, root)
                    if areas and not any(rel == a or rel.startswith(a.rstrip("/") + "/") for a in areas):
                        continue
                    out.append((fp, rel))
    return out


def area_of(rel: str) -> str:
    parts = rel.split(os.sep)
    if len(parts) >= 2 and parts[0] in ("src", "tools", "tests"):
        return f"{parts[0]}/{parts[1]}"
    return parts[0]


def main(argv: Optional[List[str]] = None) -> int:
    ap = argparse.ArgumentParser(description="Comment-preserving Common Lisp C-ism bulk idiomizer.")
    ap.add_argument("paths", nargs="+", help="Files or repo directories to scan")
    ap.add_argument("--areas", action="append", default=[], help="Restrict directory scan to relative prefixes (comma-separated or repeated, e.g. --areas src/core,src/dev)")
    ap.add_argument("--dry-run", action="store_true", help="Do not write any files (default unless --write)")
    ap.add_argument("--write", "--apply", dest="write", action="store_true", help="Write changes in-place")
    ap.add_argument("--check", action="store_true", help="Exit 1 if any file would change (CI mode)")
    ap.add_argument("--stats", action="store_true", help="Print detailed per-rule and per-area statistics")
    ap.add_argument("--samples", type=int, default=0, help="Print up to N sample unified diff hunks")
    ap.add_argument("--single-if", action="store_true", help="Also rewrite 1-armed (if c b [nil]) -> (when c b) and (if c nil b) -> (unless c b)")
    ap.add_argument("--no-sym-case", action="store_true", help="Only emit CASE for integer keys")
    args = ap.parse_args(argv)

    areas_list = [p.strip() for item in args.areas for p in item.split(",") if p.strip()]
    files = iter_lisp_files(args.paths, areas=areas_list or None)
    total_stats: Counter = Counter()
    total_extra: Counter = Counter()
    by_area: defaultdict = defaultdict(Counter)
    files_changed = 0
    parse_errors: List[Tuple[str, str]] = []
    samples_by_rule: defaultdict = defaultdict(list)

    rule_keys = [
        "if-progn->when",
        "if-not-progn->unless",
        "single-if->when",
        "single-if->unless",
        "nested-if->cond",
        "or-eq->case:int",
        "or-eq->case:sym",
    ]

    for fp, rel in files:
        src = open(fp, "r", encoding="utf-8", errors="replace").read()
        try:
            out, st, ext = rewrite_source(
                src,
                allow_sym_case=not args.no_sym_case,
                single_if=args.single_if,
            )
        except Exception as e:
            parse_errors.append((rel, str(e)))
            continue

        total_stats.update(st)
        total_extra.update(ext)
        ar = area_of(rel)
        for k, v in st.items():
            by_area[ar][k] += v

        if out != src:
            files_changed += 1
            if args.write and not args.dry_run and not args.check:
                with open(fp, "w", encoding="utf-8") as f:
                    f.write(out)
            if args.samples > 0:
                diff_lines = list(difflib.unified_diff(
                    src.splitlines(), out.splitlines(),
                    fromfile=f"a/{rel}", tofile=f"b/{rel}", n=1, lineterm="",
                ))
                header = diff_lines[:2]
                hunks: List[List[str]] = []
                cur: List[str] = []
                for ln in diff_lines[2:]:
                    if ln.startswith("@@"):
                        if cur:
                            hunks.append(cur)
                        cur = [ln]
                    else:
                        cur.append(ln)
                if cur:
                    hunks.append(cur)
                for h in hunks:
                    if len(h) > 22:
                        continue
                    added = "\n".join(l for l in h if l.startswith("+"))
                    if "(case " in added:
                        bucket = "or-eq->case"
                    elif "(cond" in added:
                        bucket = "nested-if->cond"
                    elif "(unless " in added:
                        bucket = "if-not-progn->unless"
                    elif "(when " in added:
                        bucket = "if-progn->when"
                    else:
                        bucket = "other"
                    if len(samples_by_rule[bucket]) < max(3, args.samples // 4 + 1):
                        samples_by_rule[bucket].append("\n".join(header + h))

    total_rewrites = sum(total_stats[k] for k in rule_keys)
    print(f"Scanned {len(files)} .lisp files ({len(parse_errors)} parse errors), {files_changed} files would change, {total_rewrites} total rewrites.")

    if args.stats or args.dry_run:
        print("\n=== Rewrites by Rule ===")
        for k in rule_keys:
            if total_stats[k] or not k.startswith("single-if"):
                print(f"  {k:24s}: {total_stats[k]:6d}")
        print("\n=== Guardrail Skips ===")
        for k in ["skipped_comment", "skipped_quote", "skipped_quasiquote", "skipped_vector"]:
            print(f"  {k:24s}: {total_stats[k]:6d}")

    if args.stats:
        print("\n=== Rewrites by Area ===")
        print(f"  {'area':22s} {'when':>6s} {'unless':>7s} {'cond':>6s} {'case:i':>7s} {'case:s':>7s} {'total':>7s} {'sk_cm':>6s}")
        rows = []
        for ar, c in by_area.items():
            tot = sum(c[k] for k in rule_keys)
            if tot > 0 or c["skipped_comment"] > 0:
                rows.append((tot, ar, c))
        for tot, ar, c in sorted(rows, reverse=True):
            w_cnt = c["if-progn->when"] + c["single-if->when"]
            u_cnt = c["if-not-progn->unless"] + c["single-if->unless"]
            print(
                f"  {ar:22s} {w_cnt:6d} {u_cnt:7d} "
                f"{c['nested-if->cond']:6d} {c['or-eq->case:int']:7d} {c['or-eq->case:sym']:7d} "
                f"{tot:7d} {c['skipped_comment']:6d}"
            )

    if parse_errors:
        print("\n=== Parse Errors ===")
        for rel, err in parse_errors[:20]:
            print(f"  {rel}: {err}")

    if args.samples > 0:
        print("\n=== Sample Diffs ===")
        shown = 0
        for bucket in ["if-progn->when", "if-not-progn->unless", "nested-if->cond", "or-eq->case"]:
            if not samples_by_rule[bucket]:
                continue
            print(f"\n--- Samples: {bucket} ---")
            for s in samples_by_rule[bucket][:max(2, args.samples // 4)]:
                print(s)
                print()
                shown += 1
                if shown >= args.samples:
                    break

    if parse_errors:
        return 1
    if args.check and files_changed > 0:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
