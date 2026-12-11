#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""ipclist: the IPC interfaces and commands of the Switch (Horizon) and the 3DS as xspe's Lisp declares them,
collected without Lisp.

Usage: ipclist.py [--sizes | --ctr-sizes | --hooks | --hle] DIR...

Reads each .lisp file under each DIR (sorted) as s-expressions and collects the top-level forms
(src/sys/horizon/ipc/README.md, "Declarations"):

  (defipc-interface "Name" :services ("svc:" ...) :fallback "f")        and, in the generated table, :commands
  (defipc-alias "svc:" "Name")
  (defipc-type "Name" TYPE)
  (defipc-command "Interface" ID "Name" :args (...) :buffers (...) ... BODY...)

and the 3DS's (src/sys/ctr/README.md, "IPC and the services"):

  (defctr-interface "name" :services ("srv:" ...) :commands ())
  (ctr-alias "service" "name")
  (defctr-command "Interface" ID "Name" :args (...) :outs (...) :out-handles (...) BODY...)
  (defctr-raw-command "Interface" ID (NORMAL TRANSLATE) BODY...)

and the Switch's nn hooks (src/sys/horizon/nn/README.md, "Declarations"):

  (defhook HANDLER "SYMBOL" :family F :ret TYPE :args ((NAME TYPE) ...) [:key K :lo LO :hi HI] ... BODY...)

and the HLE declarations of the Orbis libraries (src/sys/orbis/hle/hle.lisp) and of the Vita
(src/sys/vita/hle/hle.lisp), in the shared prototype grammar (src/core/hook.lisp):

  (defhle "LIB" "NAME" :ret TYPE :args ((NAME TYPE) ...) [:variadic 1] [:via V] BODY...)
  (defhle-named "LIB" "#NID" "NAME" :ret TYPE :args (...) BODY...)
  (defhle-todo "LIB" "NAME" ["NAME" :ret TYPE :args (...)] ...)
  (defvhle "NAME" :ret TYPE :args (...) BODY...)   (defvhle-nid NID "NAME" :ret ...)   (defvhle-todo "NAME" ...)

and the Xbox Series X|S's (src/sys/xsx/hle/hle.lisp), ABI :win64, a defxhle with no :ret taking its table's
prototype (src/sys/xsx/gen/exports.lisp):

  (defxdll "DLL" ("NAME" ORDINAL :ret TYPE :args (...)) ...)
  (defxhle "DLL" "NAME" [:ret TYPE :args (...)] BODY...)   (defxhle ("DLL" ...) "NAME" ...)   (defxhle-todo "DLL" ...)

and the PS1 BIOS's (src/sys/ps1/bios/decl.lisp), ABI :mips-o32, via :address (syscall-like: entry and number):

  (defbios :a|:b|:c NUMBER-OR-NUMBERS "NAME" :ret TYPE :args (...) BODY...)

(the older forms, (defhle LIB NAME (PARAMS) ...), give :u64 arguments and result; a defhle-todo name with no
prototype is not a declaration).

It prints them as JSON: {"interfaces": [{"name", "services", "fallback", "commands": [{"id", "name",
"prototype", "body"}]}], "types": {...}, "ctr": [{"name", "services", "commands": [...], "raw": [{"id",
"normal", "translate"}]}], "hooks": [{"symbol", "handler", "body", "prototype"}]}, the interfaces in load order as far as the files' order gives it.
With --sizes it prints instead one line for each command, "INTERFACE<TAB>ID<TAB>NAME<TAB>IN<TAB>OUT", sorted:
the raw sizes of the request and the reply as iface.lisp lays them out (the test horizon_ipclist compares them
with the Lisp tables). With --ctr-sizes, one line for each 3DS command declared with a prototype,
"INTERFACE<TAB>ID<TAB>NAME<TAB>NORMAL<TAB>TRANSLATE<TAB>REPLY-NORMAL<TAB>REPLY-TRANSLATE", sorted: the header's
word counts as src/sys/ctr/ipc/iface.lisp lays the command out (the test ctr_ipclist). With --hooks, one line
for each hook, "SYMBOL<TAB>HANDLER<TAB>RET<TAB>ARGS<TAB>KEY<TAB>LO<TAB>HI<TAB>VIA", sorted (the test nx_hooklist).
With --hle, one line for each HLE declaration, "ABI<TAB>NAME<TAB>RET<TAB>TYPES<TAB>VIA" (TYPES the argument types
joined by ","; VIA the platform's default when the form gives none), sorted (the tests orbis_hookdecl,
vita_hookdecl and xsx_hookdecl compare them with ctil's table).
"""
import json
import os
import re
import sys


class Sym(str):
    """a symbol, upper case"""


def read_forms(text):
    """the top-level forms of TEXT: lists, strings, integers and symbols; ' ` , ,@ #' read as (quote x) etc."""
    pos = 0
    n = len(text)

    def skip():
        nonlocal pos
        while pos < n:
            c = text[pos]
            if c in " \t\r\n\f":
                pos += 1
            elif c == ";":
                while pos < n and text[pos] != "\n":
                    pos += 1
            elif text.startswith("#|", pos):
                depth = 0
                while pos < n:
                    if text.startswith("#|", pos):
                        depth += 1
                        pos += 2
                    elif text.startswith("|#", pos):
                        depth -= 1
                        pos += 2
                        if not depth:
                            break
                    else:
                        pos += 1
            else:
                return

    def atom(tok):
        if re.fullmatch(r"[+-]?\d+\.?", tok):
            return int(tok.rstrip("."))
        m = re.fullmatch(r"#([xXbBoO])([+-]?[0-9A-Fa-f]+)", tok)
        if m:
            return int(m.group(2), {"x": 16, "b": 2, "o": 8}[m.group(1).lower()])
        return Sym(tok.upper())

    def read():
        nonlocal pos
        skip()
        c = text[pos]
        if c == "(":
            pos += 1
            out = []
            while True:
                skip()
                if text[pos] == ")":
                    pos += 1
                    return out
                if text[pos] == "." and text[pos + 1] in " \t\n":
                    pos += 1
                    out.append(Sym("."))
                    continue
                out.append(read())
        if c == '"':
            pos += 1
            s = []
            while text[pos] != '"':
                if text[pos] == "\\":
                    pos += 1
                s.append(text[pos])
                pos += 1
            pos += 1
            return "".join(s)
        if c in "'`":
            pos += 1
            return [Sym("QUOTE"), read()]
        if c == ",":
            pos += 2 if text[pos + 1] == "@" else 1
            return [Sym("UNQUOTE"), read()]
        if text.startswith("#'", pos):
            pos += 2
            return [Sym("FUNCTION"), read()]
        if text.startswith("#\\", pos):
            pos += 3
            while pos < n and text[pos] not in " \t\r\n()":
                pos += 1
            return Sym("CHAR")
        if text.startswith("#(", pos):
            pos += 1
            return read()
        if text.startswith("#+", pos) or text.startswith("#-", pos):
            pos += 2
            read()
            return read()  # the feature's form is kept: a declaration never uses one
        start = pos
        while pos < n and text[pos] not in " \t\r\n()\"';":
            if text[pos] == "|":
                pos = text.index("|", pos + 1)
            pos += 1
        return atom(text[start:pos])

    forms = []
    while True:
        skip()
        if pos >= n:
            return forms
        forms.append(read())


def plist(items):
    """a keyword plist at the start of ITEMS -> (dict, the rest)"""
    d = {}
    i = 0
    while i + 1 < len(items) and isinstance(items[i], Sym) and items[i].startswith(":"):
        d[items[i][1:].lower()] = items[i + 1]
        i += 2
    return d, items[i:]


def to_json(x):
    if isinstance(x, list):
        return [to_json(y) for y in x]
    if isinstance(x, Sym):
        return x.lower()
    return x


# ---------------------------------------------------------------- sizes (iface.lisp's layout of the raw data)

BUILTIN = {"U8": (1, 1), "U16": (2, 2), "U32": (4, 4), "U64": (8, 8), "I8": (1, 1), "I16": (2, 2),
           "I32": (4, 4), "I64": (8, 8), "S8": (1, 1), "S16": (2, 2), "S32": (4, 4), "S64": (8, 8),
           "B8": (1, 1), "BOOL": (1, 1), "F32": (4, 4), "F64": (8, 8), "PID": (8, 8), "ARUID": (8, 8)}


def type_size(spec, types):
    """(size, align) of a declaration's type"""
    if isinstance(spec, str) and not isinstance(spec, Sym):
        return types[spec]
    if isinstance(spec, Sym):
        return BUILTIN[spec]
    head = spec[0]
    if head == "BYTES":
        return spec[1], spec[2] if len(spec) > 2 else 1
    if head == "ARRAY":
        s, a = type_size(spec[1], types)
        return s * spec[2], a
    if head == "STRUCT":
        off, al = 0, 1
        for f in spec[1:]:
            s, a = type_size(f[1], types)
            off = -(-off // a) * a + s
            al = max(al, a)
        return -(-off // al) * al, al
    raise ValueError("bad type %r" % (spec,))


def raw_size(items, types, unsorted):
    order = [type_size(it[1], types) for it in items]
    if not unsorted:
        order = sorted(order, key=lambda sa: sa[1])  # Python's sort is stable
    off = 0
    for s, a in order:
        off = -(-off // a) * a + s
    return off


CTR_WORDS = {"U32": 1, "U64": 2, "PID": 0}


def ctr_words(spec):
    return spec[1] // 4 if isinstance(spec, list) else CTR_WORDS[spec]


def ctr_counts(p):
    """(normal, translate, reply-normal, reply-translate) of a DEFCTR-COMMAND's prototype"""
    args = p.get("args", [])
    pid = any(a[1] == "PID" for a in args)
    runs, prev = 0, None
    for h in p.get("out-handles", []):
        if h[1] != prev:
            runs += 1
        prev = h[1]
    return (sum(ctr_words(a[1]) for a in args), 2 if pid else 0,
            1 + sum(ctr_words(a[1]) for a in p.get("outs", [])), len(p.get("out-handles", [])) + runs)


def collect(dirs):
    ifaces, order, types, aliases = {}, [], {}, []
    pending = []
    ctr, ctr_order, ctr_aliases, ctr_pending = {}, [], [], []
    hooks = []
    hle = []
    xtable, xpending = {}, []

    def hle_decl(abi, name, p, default_ret, default_via):
        if "args" not in p:
            return
        hle.append({"abi": abi, "name": name, "ret": to_json(p.get("ret", default_ret)),
                    "types": [to_json(a[1]) for a in p["args"] or []],
                    "via": to_json(p.get("via", default_via)),
                    "install": to_json(p.get("install", Sym(":THUNK")))})

    for d in dirs:
        for root, _, files in sorted(os.walk(d)):
            for fn in sorted(files):
                if not fn.endswith(".lisp"):
                    continue
                for form in read_forms(open(os.path.join(root, fn), encoding="utf-8").read()):
                    if not isinstance(form, list) or not form or not isinstance(form[0], Sym):
                        continue
                    head = form[0]
                    if head == "DEFIPC-INTERFACE":
                        p, _ = plist(form[2:])
                        svcs = [s if isinstance(s, str) else s[0] for s in p.get("services", [])]
                        f = ifaces.setdefault(form[1], {"name": form[1], "services": [], "fallback": "stub_ok",
                                                        "commands": []})
                        f["services"] = svcs
                        f["fallback"] = p.get("fallback", "stub_ok")
                        if form[1] not in order:
                            order.append(form[1])
                        for c in p.get("commands", []):
                            cp, _ = plist(c[3:])
                            f["commands"].append({"id": c[0], "name": c[2], "generated": True,
                                                  "in": cp["in-size"], "out": cp["out-size"],
                                                  "prototype": to_json(cp.get("args", []))})
                    elif head == "DEFIPC-ALIAS":
                        aliases.append((form[1], form[2]))
                    elif head == "DEFIPC-TYPE":
                        types[form[1]] = type_size(form[2], types)
                    elif head == "DEFIPC-COMMAND":
                        pending.append(form)
                    elif head == "DEFCTR-INTERFACE":
                        p, _ = plist(form[2:])
                        svcs = p.get("services", [])
                        ctr[form[1]] = {"name": form[1], "services": svcs if isinstance(svcs, list) else [],
                                        "commands": [], "raw": []}
                        ctr_order.append(form[1])
                    elif head == "CTR-ALIAS":
                        ctr_aliases.append((form[1], form[2]))
                    elif head in ("DEFCTR-COMMAND", "DEFCTR-RAW-COMMAND"):
                        ctr_pending.append(form)
                    elif head == "DEFHOOK" and len(form) > 2 and isinstance(form[2], str) \
                            and not isinstance(form[2], Sym):
                        p, body = plist(form[3:])
                        hooks.append({"symbol": form[2], "handler": form[1].lower(), "body": bool(body),
                                      "prototype": {k: to_json(v) for k, v in p.items()}})
                    elif head in ("DEFHLE", "DEFHLE-NAMED") and len(form) > 3:
                        name, rest = (form[2], form[3:]) if head == "DEFHLE" else (form[2], form[4:])
                        if not isinstance(name, str) or isinstance(name, Sym):
                            continue
                        if rest and isinstance(rest[0], Sym) and rest[0].startswith(":"):
                            p, _ = plist(rest)
                        else:
                            params = rest[0] if rest and isinstance(rest[0], list) else []
                            p = {"ret": Sym(":U64"), "args": [[x, Sym(":U64")] for x in params]}
                        hle_decl(":sysv-x86-64", name, p, Sym(":U64"), Sym(":IMPORT"))
                    elif head == "DEFHLE-FP" and len(form) > 4:
                        ty = (lambda k: Sym(":U64") if k == ":INT" else k)
                        hle_decl(":sysv-x86-64", form[2], {"ret": ty(form[3]), "args": [[a[0], ty(a[1])] for a in form[4]]},
                                 None, Sym(":IMPORT"))
                    elif head in ("DEFHLE-TODO", "DEFVHLE-TODO"):
                        items = form[2:] if head == "DEFHLE-TODO" else form[1:]
                        i = 0
                        while i < len(items):
                            name, i = items[i], i + 1
                            p, rest = plist(items[i:])
                            i = len(items) - len(rest)
                            hle_decl(":sysv-x86-64" if head == "DEFHLE-TODO" else ":aapcs32", name, p, None, Sym(":IMPORT"))
                    elif head == "DEFXDLL" and len(form) > 1:
                        for e in form[2:]:
                            if isinstance(e, list) and len(e) > 2:
                                p, _ = plist(e[2:])
                                xtable[(str(form[1]).lower(), e[0])] = p
                                hle_decl(":win64", e[0], p, None, Sym(":IMPORT"))
                    elif head in ("DEFXHLE", "DEFXHLE-TODO") and len(form) > 2:
                        dlls = form[1] if isinstance(form[1], list) else [form[1]]
                        if head == "DEFXHLE":
                            p, _ = plist(form[3:])
                            xpending.append((dlls, form[2], p))
                        else:
                            items, i = form[2:], 0
                            while i < len(items):
                                name, i = items[i], i + 1
                                p, rest = plist(items[i:])
                                i = len(items) - len(rest)
                                hle_decl(":win64", name, p, None, Sym(":IMPORT"))
                    elif head == "DEFBIOS" and len(form) > 3 and isinstance(form[3], str):
                        # the PS1 BIOS (src/sys/ps1/bios/decl.lisp): table, number(s), name, prototype
                        p, _ = plist(form[4:])
                        hle_decl(":mips-o32", form[3], p, None, Sym(":ADDRESS"))
                    elif head in ("DEFVHLE", "DEFVHLE-NID"):
                        name, rest = (form[1], form[2:]) if head == "DEFVHLE" else (form[2], form[3:])
                        if not isinstance(name, str) or isinstance(name, Sym):
                            continue
                        if rest and isinstance(rest[0], Sym) and rest[0].startswith(":"):
                            p, _ = plist(rest)
                            hle_decl(":aapcs32", name, p, None, Sym(":IMPORT"))
                        elif head == "DEFVHLE-NID":
                            params = rest[0] if rest and isinstance(rest[0], list) else []
                            hle_decl(":aapcs32", name, {"ret": Sym(":U32"), "args": [[x, Sym(":U32")] for x in params]},
                                     None, Sym(":IMPORT"))
    for dlls, name, p in xpending:
        # a form with no :ret takes the table's prototype (src/sys/xsx/hle/hle.lisp)
        if "ret" not in p:
            p = dict(xtable.get((str(dlls[0]).lower(), name), {}), **p)
        hle_decl(":win64", name, p, None, Sym(":IMPORT"))
    for form in pending:
        p, body = plist(form[4:])
        unsorted = bool(p.get("unsorted"))
        outs = raw_size(p.get("outs", []), types, unsorted)
        entry = {
            "id": form[2], "name": form[3], "body": bool(body),
            "in": raw_size(p.get("args", []), types, unsorted), "out": -(-outs // 4) * 4,
            "prototype": {k: to_json(v) for k, v in p.items()}}
        cmds = ifaces[form[1]]["commands"]
        idx = next((i for i, c in enumerate(cmds) if c["id"] == form[2]), None)
        if idx is not None:
            if p.get("unserved"):
                continue
            cmds[idx] = entry
        else:
            cmds.append(entry)
    for svc, name in aliases:
        ifaces[name]["services"].append(svc)
    for form in ctr_pending:
        if form[0] == "DEFCTR-RAW-COMMAND":
            ctr[form[1]]["raw"].append({"id": form[2], "normal": form[3][0], "translate": form[3][1]})
            continue
        p, body = plist(form[4:])
        n, t, rn, rt = ctr_counts(p)
        ctr[form[1]]["commands"].append({"id": form[2], "name": form[3], "body": bool(body), "normal": n,
                                         "translate": t, "reply-normal": rn, "reply-translate": rt,
                                         "prototype": {k: to_json(v) for k, v in p.items()}})
    for svc, name in ctr_aliases:
        ctr[name]["services"].append(svc)
    return [ifaces[n] for n in order], types, [ctr[n] for n in ctr_order], hooks, hle


def main():
    args = sys.argv[1:]
    mode = args[0] if args and args[0] in ("--sizes", "--ctr-sizes", "--hooks", "--hle") else None
    if mode:
        args = args[1:]
    if not args:
        sys.exit(__doc__)
    ifaces, types, ctr, hooks, hle = collect(args)
    if mode == "--hooks":
        lines = sorted("%s\t%s\t%s\t%d\t%s\t%d\t%d\t%s" % (h["symbol"], h["handler"], h["prototype"]["ret"],
                                                         len(h["prototype"].get("args") or []),
                                                         h["prototype"].get("key", ":any"), h["prototype"].get("lo", 0),
                                                         h["prototype"].get("hi", 0xFFFFFFFF),
                                                         h["prototype"].get("via", ":any"))
                       for h in hooks)
        sys.stdout.write("".join(l + "\n" for l in lines))
    elif mode == "--hle":
        lines = sorted(set("%s\t%s\t%s\t%s\t%s\t%s" % (h["abi"], h["name"], h["ret"], ",".join(h["types"]), h["via"],
                                                     h["install"])
                           for h in hle))
        sys.stdout.write("".join(l + "\n" for l in lines))
    elif mode == "--ctr-sizes":
        lines = sorted("%s\t%d\t%s\t%d\t%d\t%d\t%d" % (f["name"], c["id"], c["name"], c["normal"], c["translate"],
                                                     c["reply-normal"], c["reply-translate"])
                       for f in ctr for c in f["commands"])
        sys.stdout.write("".join(l + "\n" for l in lines))
    elif mode == "--sizes":
        lines = sorted("%s\t%d\t%s\t%d\t%d" % (f["name"], c["id"], c["name"], c["in"], c["out"])
                       for f in ifaces for c in f["commands"])
        sys.stdout.write("".join(l + "\n" for l in lines))
    else:
        json.dump({"interfaces": ifaces, "types": {k: {"size": v[0], "align": v[1]} for k, v in types.items()},
                   "ctr": ctr, "hooks": hooks, "hle": hle},
                  sys.stdout, indent=1)
        sys.stdout.write("\n")


if __name__ == "__main__":
    main()
