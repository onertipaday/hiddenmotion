# /// script
# requires-python = ">=3.11"
# dependencies = ["numpy", "opencv-python-headless", "rembg[cpu]", "requests"]
# ///
"""Build the bundled Muybridge silhouette sequences (inst/extdata/muybridge_*).

Sources (public domain, Eadweard Muybridge, Animal Locomotion, 1887; scans by
USC Digital Library via Wikimedia Commons):
  cat:    plate 719 "Cat galloping"           (4 x 5 lateral frames)
  runner: plate 060 "Man in pelvis cloth running at a half-mile gait"
          (top two rows: 2 x 5 lateral frames; the frontal bottom row is unused)

Steps: download -> cut tiles -> BiRefNet salient-object mask (rembg) ->
largest component + hole filling (+ head repair for the runner, whose dark
hair is lost against the dark backdrop) -> centre on centroid x -> choose the
sub-sequence whose last frame best matches its first (closing stride) ->
write PNG frames (black figure on white).

Run from the package root:  uv run data-raw/muybridge_silhouettes.py [cache_dir] [cat] [runner]
"""
from __future__ import annotations

import sys
from dataclasses import dataclass
from pathlib import Path

import cv2
import numpy as np
import requests

UA = {"User-Agent": "hiddenmotion-data-raw/0.1"}
API = "https://commons.wikimedia.org/w/api.php"
THUMB_W = 3000  # Commons serves a 3840 px rendition for this request on these files


@dataclass(frozen=True)
class Plate:
    name: str
    title: str
    rows: tuple[tuple[int, int], ...]   # (y0, y1) per row band, in 3840-px coords
    x_range: tuple[int, int]
    n_cols: int
    fix_head: bool
    out_height: int


PLATES = (
    Plate("cat", "File:Cat galloping (rbm-QP301M8-1887-719).jpg",
          ((880, 1178), (1200, 1491), (1510, 1799), (1824, 2115)), (883, 2970), 5, False, 300),
    Plate("runner", "File:Man in pelvis cloth running at a half-mile gait (rbm-QP301M8-1887-060).jpg",
          ((724, 1146), (1180, 1618)), (979, 2861), 5, True, 400),
)


# ---- I/O -------------------------------------------------------------------
def download(title: str, cache: Path) -> np.ndarray:
    path = cache / (title.split(":", 1)[1].replace(" ", "_"))
    if not path.exists():
        r = requests.get(API, params={"action": "query", "prop": "imageinfo", "iiprop": "url",
                                      "iiurlwidth": THUMB_W, "titles": title, "format": "json"},
                         headers=UA, timeout=60)
        page = next(iter(r.json()["query"]["pages"].values()))
        url = page["imageinfo"][0]["thumburl"]
        path.write_bytes(requests.get(url, headers=UA, timeout=120).content)
    img = cv2.imread(str(path))
    if img is None or img.shape[1] != 3840:
        sys.exit(f"Unexpected download for {title}: {None if img is None else img.shape}")
    return img


# ---- pure steps ------------------------------------------------------------
def cut_tiles(img: np.ndarray, p: Plate) -> list[np.ndarray]:
    x0, x1 = p.x_range
    w = (x1 - x0) / p.n_cols
    tiles = [img[y0:y1, int(x0 + k * w):int(x0 + (k + 1) * w)]
             for (y0, y1) in p.rows for k in range(p.n_cols)]
    h = min(t.shape[0] for t in tiles)
    wd = min(t.shape[1] for t in tiles)
    return [t[-h:, :wd] for t in tiles]   # bottom-aligned: same ground line in every frame


def clean(prob: np.ndarray) -> np.ndarray:
    m = (prob > 127).astype(np.uint8)
    n, lab, stats, _ = cv2.connectedComponentsWithStats(m, 8)
    if n < 2:
        raise ValueError("empty mask")
    m = (lab == 1 + np.argmax(stats[1:, cv2.CC_STAT_AREA])).astype(np.uint8)
    # fill holes: flood the background from the border
    ff = np.pad(m, 1) * 255
    cv2.floodFill(ff, None, (0, 0), 128)
    return ((ff[1:-1, 1:-1] != 128)).astype(np.uint8)


def repair_head(m: np.ndarray) -> np.ndarray:
    """Add an ellipse for the skull behind the face (runner faces +x)."""
    ys, xs = np.nonzero(m)
    top, height = ys.min(), ys.max() - ys.min()
    hh = 0.12 * height                                  # head ~ 1/8 of a running figure
    band = (ys < top + 0.6 * hh)
    face_x = xs[band].mean()
    out = m.copy()
    cv2.ellipse(out, (int(face_x - 0.18 * hh), int(top + 0.55 * hh)),
                (int(0.42 * hh), int(0.55 * hh)), 0, 0, 360, 1, -1)
    k = cv2.getStructuringElement(cv2.MORPH_ELLIPSE, (9, 9))
    return cv2.morphologyEx(out, cv2.MORPH_CLOSE, k)


def centre(masks: list[np.ndarray], pad: int = 12) -> list[np.ndarray]:
    """Shift every frame so its centroid x is the same; keep plate y (ground line)."""
    cx = [np.nonzero(m)[1].mean() for m in masks]
    target = float(np.mean(cx))
    shifted = [np.roll(m, int(round(target - c)), axis=1) for m, c in zip(masks, cx)]
    union = np.any(np.stack(shifted), axis=0)
    ys, xs = np.nonzero(union)
    return [s[max(0, ys.min() - pad):ys.max() + pad, max(0, xs.min() - pad):xs.max() + pad]
            for s in shifted]


def iou(a: np.ndarray, b: np.ndarray) -> float:
    return float((a & b).sum() / max(1, (a | b).sum()))


def best_cycle(masks: list[np.ndarray], min_len: int) -> tuple[int, int, float]:
    """(start, length, IoU(first, frame after last)) maximising closure."""
    best = (0, len(masks), -1.0)
    for i in range(len(masks)):
        for j in range(i + min_len, len(masks)):
            s = iou(masks[i] > 0, masks[j] > 0) + 0.004 * (j - i)   # mild preference for longer loops
            if s > best[2]:
                best = (i, j - i, s)
    return best


# ---- entry point -----------------------------------------------------------
def main(root: Path, cache: Path, only: set[str]) -> None:
    from rembg import new_session, remove
    sess = new_session("birefnet-general")
    cache.mkdir(parents=True, exist_ok=True)
    for p in (p for p in PLATES if not only or p.name in only):
        tiles = cut_tiles(download(p.title, cache), p)
        masks = [clean(np.asarray(remove(t, session=sess, only_mask=True))) for t in tiles]
        if p.fix_head:
            masks = [repair_head(m) for m in masks]
        masks = centre(masks)
        start, length, score = best_cycle(masks, min_len=5 if p.name == "runner" else 8)
        cyc = masks[start:start + length]
        scale = p.out_height / cyc[0].shape[0]
        out = root / "inst" / "extdata" / f"muybridge_{p.name}"
        out.mkdir(parents=True, exist_ok=True)
        for old in out.glob("frame_*.png"):
            old.unlink()
        for k, m in enumerate(cyc):
            img = cv2.resize(m * 255, None, fx=scale, fy=scale, interpolation=cv2.INTER_AREA)
            cv2.imwrite(str(out / f"frame_{k + 1:02d}.png"), 255 - (img > 127).astype(np.uint8) * 255)
        print(f"{p.name}: frames {start + 1}-{start + length} of {len(masks)}, "
              f"closure score {score:.3f}, size {img.shape[1]}x{img.shape[0]}")


if __name__ == "__main__":
    main(Path.cwd(), Path(sys.argv[1]) if len(sys.argv) > 1 else Path("data-raw/cache"), set(sys.argv[2:]))
