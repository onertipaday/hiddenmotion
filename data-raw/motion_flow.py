# /// script
# requires-python = ">=3.11"
# dependencies = ["numpy", "opencv-python-headless"]
# ///
"""Score how well optical flow alone recovers the figure (see motion_modes.R).

Usage: uv run --script data-raw/motion_flow.py <root> <out.csv> <out.png>
<root>/meta.csv lists one rendered setting per row (raw RGBA frames and the
true silhouettes, both row-major uint8).
"""
import csv
import sys
from pathlib import Path

import cv2
import numpy as np

FARNEBACK = dict(pyr_scale=0.5, levels=3, winsize=15, iterations=3, poly_n=5, poly_sigma=1.2, flags=0)
THIN = cv2.getStructuringElement(cv2.MORPH_ELLIPSE, (15, 15))  # opening radius 7 px


def score(row: dict) -> tuple[dict, np.ndarray]:
    n, w, h = int(row["frames"]), int(row["width"]), int(row["height"])
    bg, fig = float(row["bg_vx"]), float(row["fig_vx"])
    frames = np.fromfile(Path(row["dir"]) / "frames.rgba", np.uint8).reshape(n, h, w, 4)
    truth = np.fromfile(Path(row["dir"]) / "truth.u8", np.uint8).reshape(n, h, w).astype(bool)
    gray = [cv2.cvtColor(f, cv2.COLOR_RGBA2GRAY) for f in frames]
    acc = {"iou": [], "body": [], "thin": [], "false_pos": []}
    example = None
    for f in range(n):
        flow = cv2.calcOpticalFlowFarneback(gray[f], gray[(f + 1) % n], None, **FARNEBACK)
        pred = np.abs(flow[..., 0] - fig) < np.abs(flow[..., 0] - bg)
        t = truth[f]
        if not t.any() or t[:, 0].any() or t[:, -1].any():  # score only a fully visible figure
            continue
        body = cv2.morphologyEx(t.astype(np.uint8), cv2.MORPH_OPEN, THIN).astype(bool)
        thin = t & ~body
        acc["iou"].append((pred & t).sum() / (pred | t).sum())
        acc["body"].append(pred[body].mean() if body.any() else np.nan)
        acc["thin"].append(pred[thin].mean() if thin.any() else np.nan)
        acc["false_pos"].append(pred[~t].mean())
        if example is None and abs(int(np.median(np.nonzero(t)[1])) - w // 2) < w // 8:
            example = pred
    means = {k: round(float(np.nanmean(v)), 3) for k, v in acc.items()}
    speeds = {"bg_px_per_frame": round(bg, 2), "figure_px_per_frame": round(fig, 2)}
    return {"setting": row["setting"], **speeds, "frames_scored": len(acc["iou"]), **means}, example


def main(root: str, out_csv: str, out_png: str) -> None:
    with open(Path(root) / "meta.csv", newline="") as fh:
        rows = list(csv.DictReader(fh))
    results, panels = zip(*(score(r) for r in rows))
    with open(out_csv, "w", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=list(results[0]))
        writer.writeheader()
        writer.writerows(results)
    tiles = []
    for res, pred in zip(results, panels):
        tile = cv2.resize((~pred).astype(np.uint8) * 255, (360, 360), interpolation=cv2.INTER_AREA)
        tile = tile[90:270]  # the figure's band
        tile = cv2.copyMakeBorder(tile, 64, 0, 6, 6, cv2.BORDER_CONSTANT, value=255)
        for k, line in enumerate(res["setting"].split(", ")):
            cv2.putText(tile, line, (8, 26 + 28 * k), cv2.FONT_HERSHEY_SIMPLEX, 0.8, 0, 2, cv2.LINE_AA)
        tiles.append(tile)
    cv2.imwrite(out_png, np.hstack(tiles), [cv2.IMWRITE_PNG_COMPRESSION, 9])


if __name__ == "__main__":
    main(*sys.argv[1:4])
