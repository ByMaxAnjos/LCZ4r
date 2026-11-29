#!/usr/bin/env python3
"""Turn the bundled landing-page export into a static, fast-loading page.

The design tool exports a single ~10 MB index.html that unpacks itself in the
browser (blank screen + "Unpacking..."). This script extracts the assets to
landing-assets/, optimises the heavy images (PNG -> WebP, GIF -> MP4), adds
title/description/Open Graph/favicon and writes a plain index.html.

Usage (from the package root):
    python3 tools/unbundle_landing.py dev/landing-bundled.html
Needs: Pillow, cwebp, ffmpeg.
"""
import base64, gzip, json, re, shutil, subprocess, sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

SITE = "https://bymaxanjos.github.io/LCZ4r/"
TITLE = "LCZ4Everyone · Open tools for Local Climate Zones and urban heat islands"
DESC = ("One methodological core, five ways to apply it: the LCZ4r R package, "
        "the LCZ4py Python library, the LCZ Studio desktop app, the QGIS plugin "
        "and an interactive platform for Local Climate Zone and urban heat "
        "island analysis.")
GRID = [("#D10000", 0, 0), ("#FF9955", 1, 0), ("#006A00", 2, 0),
        ("#BCBCBC", 0, 1), ("#B9DB79", 1, 1), ("#6A6AFF", 2, 1)]
OUT = Path("landing-assets")
MAX_W = 1600  # px; images are shown at most ~1100 px wide (2x retina covered)


def blocks(html):
    def get(kind):
        m = re.search(rf'<script type="__bundler/{kind}">\s*(.*?)\s*</script>', html, re.S)
        return json.loads(m.group(1))
    return get("manifest"), get("ext_resources"), get("template")


def run(*cmd):
    subprocess.run(cmd, check=True, capture_output=True)


def to_webp(src, dst, max_w=MAX_W, q=80):
    im = Image.open(src)
    if im.width > max_w:
        im = im.resize((max_w, round(im.height * max_w / im.width)), Image.LANCZOS)
    im.save(dst, "WEBP", quality=q, method=6)


def grid_svg(extra=""):
    rects = "".join(f'<rect x="{x*160}" y="{y*160}" width="150" height="150" rx="20" fill="{c}"/>'
                    for c, x, y in GRID)
    return f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 470 310"{extra}>{rects}</svg>'


def og_image(dst):
    W, H = 1200, 630
    im = Image.new("RGB", (W, H), "#ffffff")
    d = ImageDraw.Draw(im)
    s, x0, y0 = 110, 120, 150
    for c, x, y in GRID:
        d.rounded_rectangle([x0 + x * s, y0 + y * s, x0 + x * s + s - 10, y0 + y * s + s - 10], 18, fill=c)
    try:
        big = ImageFont.truetype("/System/Library/Fonts/Helvetica.ttc", 78, index=1)
        small = ImageFont.truetype("/System/Library/Fonts/Helvetica.ttc", 34)
    except OSError:
        big = small = ImageFont.load_default()
    d.text((500, 205), "LCZ4Everyone", font=big, fill="#1d1d1f")
    d.text((500, 315), "Open tools for Local Climate Zones", font=small, fill="#6e6e73")
    d.text((500, 360), "and urban heat island analysis", font=small, fill="#6e6e73")
    d.text((120, 520), "R  ·  Python  ·  Desktop  ·  QGIS  ·  Web", font=small, fill="#0b6b46")
    im.save(dst, "PNG", optimize=True)


def main(bundle):
    manifest, ext_res, tpl = blocks(Path(bundle).read_text(encoding="utf-8"))
    if OUT.exists():
        shutil.rmtree(OUT)
    OUT.mkdir()
    raw = OUT / "_raw"
    raw.mkdir()

    paths = {}  # uuid -> published path
    used = {r["uuid"] for r in ext_res}
    for uuid, e in manifest.items():
        if uuid not in tpl and uuid not in used:
            continue  # leftover asset nothing references (e.g. the old PNG logo)
        data = base64.b64decode(e["data"])
        if e["compressed"]:
            data = gzip.decompress(data)
        src = raw / uuid
        src.write_bytes(data)
        mime, short = e["mime"], uuid[:8]
        if mime == "text/javascript":
            head = data[:400].decode("utf-8", "ignore")
            name = ("react-dom" if "react-dom.production" in head else
                    "react" if "react.production" in head else
                    "dc-runtime" if "dc-runtime" in head else
                    "image-slot" if "image-slot" in head else short)
            dst = OUT / f"{name}.js"
            shutil.copy(src, dst)
        elif mime == "image/gif":
            dst = OUT / f"{short}.mp4"
            run("ffmpeg", "-y", "-i", str(src), "-movflags", "+faststart", "-pix_fmt", "yuv420p",
                "-vf", "scale=trunc(iw/2)*2:trunc(ih/2)*2", "-c:v", "libx264", "-crf", "26",
                "-preset", "slow", "-an", str(dst))
            to_webp(src, OUT / f"{short}-poster.webp")
        elif mime in ("image/png", "image/webp"):
            dst = OUT / f"{short}.webp"
            to_webp(src, dst)
        elif mime == "image/jpeg":  # team avatars, shown small
            dst = OUT / f"{short}.webp"
            to_webp(src, dst, max_w=320, q=82)
        else:
            dst = OUT / f"{short}{Path(mime).name}"
            shutil.copy(src, dst)
        paths[uuid] = dst.as_posix()
    shutil.rmtree(raw)

    # GIF <img> -> autoplaying muted <video> (same look, ~10x smaller)
    def gif_to_video(m):
        uuid, alt, style = m.group(1), m.group(2), m.group(3)
        mp4 = paths[uuid]
        poster = mp4.replace(".mp4", "-poster.webp")
        return (f'<video src="{mp4}" poster="{poster}" autoplay muted loop playsinline '
                f'preload="metadata" aria-label="{alt}" style="{style};display:block"></video>')
    gifs = [u for u, e in manifest.items() if e["mime"] == "image/gif"]
    for u in gifs:
        tpl = re.sub(rf'<img src="({u})" alt="([^"]*)" style="([^"]*)">', gif_to_video, tpl)

    for uuid, p in paths.items():
        tpl = tpl.replace(uuid, p)
    tpl = re.sub(r'\s+(integrity|crossorigin)="[^"]*"', "", tpl)
    # lazy-load every image below the fold (header logo is inline SVG)
    tpl = re.sub(r"<img (?![^>]*loading=)", '<img loading="lazy" decoding="async" ', tpl)

    (OUT / "favicon.svg").write_text(grid_svg(), encoding="utf-8")
    Image.new("RGB", (180, 180), "white").save(OUT / "apple-touch-icon.png")
    ati = Image.open(OUT / "apple-touch-icon.png")
    d = ImageDraw.Draw(ati)
    for c, x, y in GRID:
        d.rounded_rectangle([12 + x * 53, 40 + y * 53, 12 + x * 53 + 49, 40 + y * 53 + 49], 8, fill=c)
    ati.save(OUT / "apple-touch-icon.png")
    og_image(OUT / "og.png")

    resources = {r["id"]: paths[r["uuid"]] for r in ext_res if r["uuid"] in paths}
    head = f"""
<title>{TITLE}</title>
<meta name="description" content="{DESC}">
<link rel="canonical" href="{SITE}">
<meta name="theme-color" content="#fbfbfd">
<link rel="icon" href="{OUT}/favicon.svg" type="image/svg+xml">
<link rel="apple-touch-icon" href="{OUT}/apple-touch-icon.png">
<meta property="og:type" content="website">
<meta property="og:site_name" content="LCZ4Everyone">
<meta property="og:title" content="{TITLE}">
<meta property="og:description" content="{DESC}">
<meta property="og:url" content="{SITE}">
<meta property="og:image" content="{SITE}{OUT}/og.png">
<meta property="og:image:width" content="1200">
<meta property="og:image:height" content="630">
<meta name="twitter:card" content="summary_large_image">
<link rel="preload" href="{resources.get('https://unpkg.com/react@18.3.1/umd/react.production.min.js', '')}" as="script">
<link rel="preload" href="{resources.get('https://unpkg.com/react-dom@18.3.1/umd/react-dom.production.min.js', '')}" as="script">
<script>window.__resources = {json.dumps(resources)};</script>"""
    tpl = tpl.replace("<html>", '<html lang="en">', 1)
    tpl = tpl.replace('<meta name="viewport" content="width=device-width, initial-scale=1">',
                      '<meta name="viewport" content="width=device-width, initial-scale=1">' + head, 1)
    Path("index.html").write_text(tpl, encoding="utf-8")

    total = sum(f.stat().st_size for f in OUT.iterdir())
    print(f"index.html {Path('index.html').stat().st_size/1024:.0f} KB, "
          f"{OUT}/ {total/1024:.0f} KB in {len(list(OUT.iterdir()))} files")


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "dev/landing-bundled.html")
