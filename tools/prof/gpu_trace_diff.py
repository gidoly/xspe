#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the xspe contributors
"""Cross-GPU-backend visual and frame regression diff tool for xspe.

Compares binary PPM (P6) or raw RGBA frame dumps (e.g. Vulkan vs DX12 vs
Metal vs software renderer outputs) using pure Python 3 stdlib.

Computes exact pixel-mismatch count and percentage, max per-channel abs diff,
MAE, RMSE, PSNR (dB), and bounding box (x0, y0, x1, y1) of differing pixels.
Optionally writes a visual diff P6 PPM highlighting changed pixels in magenta.

Examples:
    python3 tools/prof/gpu_trace_diff.py vk.ppm dx12.ppm --diff-out diff.ppm
    python3 tools/prof/gpu_trace_diff.py ref.ppm cand.ppm --max-mae 1.0 --min-psnr 40 --json
    python3 tools/prof/gpu_trace_diff.py ref.rgba cand.rgba --width 64 --height 64
"""

from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path
from typing import Sequence


def _read_ppm_token(data: bytes, pos: int) -> tuple[bytes, int]:
    """Read next whitespace-delimited PPM header token, skipping # comments."""
    n = len(data)
    while pos < n:
        ch = data[pos]
        if ch in b" \t\r\n\f\v":
            pos += 1
        elif ch == ord("#"):
            while pos < n and data[pos] != ord("\n"):
                pos += 1
        else:
            break
    if pos >= n:
        raise ValueError("unexpected EOF in PPM header")
    start = pos
    while pos < n and data[pos] not in b" \t\r\n\f\v#":
        pos += 1
    return data[start:pos], pos


def read_ppm_p6(path: Path) -> tuple[int, int, int, bytes]:
    """Read a binary P6 PPM image. Returns (width, height, channels=3, pixel_bytes)."""
    data = path.read_bytes()
    magic, pos = _read_ppm_token(data, 0)
    if magic != b"P6":
        raise ValueError(f"{path}: expected P6 PPM magic, got {magic!r}")
    w_tok, pos = _read_ppm_token(data, pos)
    h_tok, pos = _read_ppm_token(data, pos)
    max_tok, pos = _read_ppm_token(data, pos)
    width = int(w_tok)
    height = int(h_tok)
    maxval = int(max_tok)
    if width <= 0 or height <= 0:
        raise ValueError(f"{path}: invalid PPM dimensions {width}x{height}")
    if maxval != 255:
        raise ValueError(f"{path}: only 8-bit PPM (maxval=255) is supported, got {maxval}")
    if pos >= len(data):
        raise ValueError(f"{path}: missing pixel data after PPM header")
    # Exactly one whitespace byte separates header maxval from binary pixel data.
    if data[pos] in b" \t\r\n\f\v":
        pos += 1
    expected = width * height * 3
    pixels = data[pos : pos + expected]
    if len(pixels) != expected:
        raise ValueError(f"{path}: truncated PPM data ({len(pixels)} < {expected} bytes)")
    return width, height, 3, pixels


def write_ppm_p6(path: Path, width: int, height: int, rgb: bytes | bytearray) -> None:
    """Write a binary P6 PPM image."""
    expected = width * height * 3
    if len(rgb) != expected:
        raise ValueError(f"RGB buffer size {len(rgb)} does not match {width}x{height}x3={expected}")
    header = f"P6\n{width} {height}\n255\n".encode("ascii")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(header + bytes(rgb))


def load_image(
    path: Path,
    fmt: str = "auto",
    width: int | None = None,
    height: int | None = None,
) -> tuple[int, int, int, bytes]:
    """Load a P6 PPM or raw RGBA image."""
    if not path.is_file():
        raise FileNotFoundError(f"image not found: {path}")
    resolved = fmt
    if resolved == "auto":
        suffix = path.suffix.lower()
        if suffix == ".ppm":
            resolved = "ppm"
        elif suffix in (".rgba", ".raw"):
            resolved = "rgba"
        else:
            head = path.read_bytes()[:2]
            resolved = "ppm" if head == b"P6" else "rgba"
    if resolved == "ppm":
        return read_ppm_p6(path)
    if width is None or height is None or width <= 0 or height <= 0:
        raise ValueError(f"{path}: --width and --height (> 0) are required for raw RGBA")
    raw = path.read_bytes()
    expected = width * height * 4
    if len(raw) != expected:
        raise ValueError(f"{path}: RGBA size {len(raw)} does not match {width}x{height}x4={expected}")
    return width, height, 4, raw


def compare_images(
    ref_w: int,
    ref_h: int,
    ref_ch: int,
    ref_px: bytes,
    cand_w: int,
    cand_h: int,
    cand_ch: int,
    cand_px: bytes,
    *,
    channel_tol: int = 0,
    diff_out: Path | None = None,
) -> dict[str, object]:
    """Compare two equal-sized RGB or RGBA buffers and optionally write a magenta diff PPM."""
    if (ref_w, ref_h) != (cand_w, cand_h):
        raise ValueError(
            f"dimension mismatch: ref is {ref_w}x{ref_h}, cand is {cand_w}x{cand_h}"
        )
    if ref_ch != cand_ch:
        raise ValueError(f"channel count mismatch: ref has {ref_ch}, cand has {cand_ch}")

    width, height, ch = ref_w, ref_h, ref_ch
    total_pixels = width * height
    total_samples = total_pixels * ch

    diff_pixels = 0
    max_abs_diff = 0
    sum_abs = 0
    sum_sq = 0
    x0, y0, x1, y1 = width, height, -1, -1
    diff_rgb = bytearray(total_pixels * 3) if diff_out is not None else None

    for y in range(height):
        row_off = y * width
        for x in range(width):
            p_idx = row_off + x
            b_idx = p_idx * ch
            pixel_differs = False
            for c in range(ch):
                d = abs(ref_px[b_idx + c] - cand_px[b_idx + c])
                sum_abs += d
                sum_sq += d * d
                if d > max_abs_diff:
                    max_abs_diff = d
                if d > channel_tol:
                    pixel_differs = True
            if pixel_differs:
                diff_pixels += 1
                if x < x0:
                    x0 = x
                if y < y0:
                    y0 = y
                if x > x1:
                    x1 = x
                if y > y1:
                    y1 = y
                if diff_rgb is not None:
                    out_i = p_idx * 3
                    diff_rgb[out_i] = 255
                    diff_rgb[out_i + 1] = 0
                    diff_rgb[out_i + 2] = 255
            elif diff_rgb is not None:
                # Dimmed grayscale background for matching pixels so magenta stands out.
                luma = (
                    ref_px[b_idx] * 30
                    + ref_px[b_idx + 1] * 59
                    + ref_px[b_idx + 2] * 11
                ) // 250
                out_i = p_idx * 3
                diff_rgb[out_i] = luma
                diff_rgb[out_i + 1] = luma
                diff_rgb[out_i + 2] = luma

    if diff_out is not None and diff_rgb is not None:
        write_ppm_p6(diff_out, width, height, diff_rgb)

    mae = sum_abs / total_samples
    mse = sum_sq / total_samples
    rmse = math.sqrt(mse)
    psnr_db = float("inf") if mse == 0.0 else 20.0 * math.log10(255.0 / rmse)
    diff_pct = diff_pixels / total_pixels * 100.0
    bbox: list[int] | None = [x0, y0, x1, y1] if diff_pixels > 0 else None

    return {
        "width": width,
        "height": height,
        "channels": ch,
        "total_pixels": total_pixels,
        "diff_pixels": diff_pixels,
        "diff_pct": diff_pct,
        "max_abs_diff": max_abs_diff,
        "mae": mae,
        "rmse": rmse,
        "psnr_db": psnr_db,
        "bbox": bbox,
        "diff_out": str(diff_out) if diff_out is not None else None,
    }


def evaluate_thresholds(
    metrics: dict[str, object],
    *,
    max_mae: float | None = None,
    min_psnr: float | None = None,
    max_diff_pct: float | None = None,
) -> tuple[bool, list[str]]:
    """Check metrics against optional CI pass/fail thresholds."""
    failures: list[str] = []
    mae = float(metrics["mae"])  # type: ignore[arg-type]
    psnr = float(metrics["psnr_db"])  # type: ignore[arg-type]
    diff_pct = float(metrics["diff_pct"])  # type: ignore[arg-type]

    if max_mae is not None and mae > max_mae:
        failures.append(f"mae {mae:.4f} > max_mae {max_mae:.4f}")
    if min_psnr is not None and psnr < min_psnr:
        failures.append(f"psnr_db {psnr:.2f} < min_psnr {min_psnr:.2f}")
    if max_diff_pct is not None and diff_pct > max_diff_pct:
        failures.append(f"diff_pct {diff_pct:.2f}% > max_diff_pct {max_diff_pct:.2f}%")
    return len(failures) == 0, failures


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="gpu_trace_diff.py",
        description="Compare P6 PPM or raw RGBA frames across GPU backends.",
    )
    parser.add_argument("ref", help="Reference image path (P6 PPM or raw RGBA).")
    parser.add_argument("cand", help="Candidate image path (P6 PPM or raw RGBA).")
    parser.add_argument(
        "--format",
        choices=("auto", "ppm", "rgba"),
        default="auto",
        help="Input image format (default: auto).",
    )
    parser.add_argument("--width", type=int, default=None, help="Width for raw RGBA inputs.")
    parser.add_argument("--height", type=int, default=None, help="Height for raw RGBA inputs.")
    parser.add_argument(
        "--channel-tol",
        type=int,
        default=0,
        help="Per-channel abs diff tolerance for counting a pixel as unchanged (default: 0).",
    )
    parser.add_argument(
        "--diff-out",
        default=None,
        help="Write a visual diff P6 PPM highlighting differing pixels in magenta.",
    )
    parser.add_argument(
        "--max-mae",
        type=float,
        default=None,
        help="Fail (exit 1) if MAE exceeds this threshold.",
    )
    parser.add_argument(
        "--min-psnr",
        type=float,
        default=None,
        help="Fail (exit 1) if PSNR (dB) falls below this threshold.",
    )
    parser.add_argument(
        "--max-diff-pct",
        type=float,
        default=None,
        help="Fail (exit 1) if differing pixel %% exceeds this threshold.",
    )
    parser.add_argument("--json", action="store_true", help="Emit structured JSON output.")
    return parser


def main(argv: Sequence[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    diff_out = Path(args.diff_out) if args.diff_out else None

    try:
        rw, rh, rch, rpx = load_image(Path(args.ref), args.format, args.width, args.height)
        cw, ch, cch, cpx = load_image(Path(args.cand), args.format, args.width, args.height)
        metrics = compare_images(
            rw,
            rh,
            rch,
            rpx,
            cw,
            ch,
            cch,
            cpx,
            channel_tol=args.channel_tol,
            diff_out=diff_out,
        )
    except (FileNotFoundError, ValueError) as exc:
        print(f"gpu_trace_diff: error: {exc}", file=sys.stderr)
        return 2

    passed, failures = evaluate_thresholds(
        metrics,
        max_mae=args.max_mae,
        min_psnr=args.min_psnr,
        max_diff_pct=args.max_diff_pct,
    )

    if args.json:
        psnr_val = float(metrics["psnr_db"])  # type: ignore[arg-type]
        payload = {
            **metrics,
            "diff_pct": round(float(metrics["diff_pct"]), 6),  # type: ignore[arg-type]
            "mae": round(float(metrics["mae"]), 6),  # type: ignore[arg-type]
            "rmse": round(float(metrics["rmse"]), 6),  # type: ignore[arg-type]
            "psnr_db": "inf" if math.isinf(psnr_val) else round(psnr_val, 6),
            "passed": passed,
            "failures": failures,
        }
        print(json.dumps(payload, indent=2))
    else:
        psnr_val = float(metrics["psnr_db"])  # type: ignore[arg-type]
        psnr_str = "inf" if math.isinf(psnr_val) else f"{psnr_val:.2f} dB"
        bbox_str = str(tuple(metrics["bbox"])) if metrics["bbox"] is not None else "none"  # type: ignore[arg-type]
        status = "PASS" if passed else "FAIL"
        print(
            f"{status}: {metrics['width']}x{metrics['height']} "
            f"diff={metrics['diff_pixels']}/{metrics['total_pixels']} "
            f"({float(metrics['diff_pct']):.2f}%) "
            f"max={metrics['max_abs_diff']} "
            f"mae={float(metrics['mae']):.4f} "
            f"rmse={float(metrics['rmse']):.4f} "
            f"psnr={psnr_str} "
            f"bbox={bbox_str}"
        )
        for f in failures:
            print(f"  threshold failed: {f}")

    return 0 if passed else 1


if __name__ == "__main__":
    raise SystemExit(main())
