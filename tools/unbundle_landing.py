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


ENH = Path(__file__).parent / "landing"
LOGOS = {  # tool -> (logo file in tools/landing/logos, wide?)
    "r": ("lcz4r.png", False), "py": ("lcz4py.svg", False), "studio": ("lcz-studio.svg", False),
    "qgis": ("qgis.png", True), "platform": ("platform.svg", False),
}
LCZ_COLORS = ["#8C0000", "#D10000", "#FF0000", "#BF4D00", "#FF6600", "#FF9955", "#FAEE05", "#BCBCBC",
              "#FFCCAA", "#555555", "#006A00", "#00AA00", "#648525", "#B9DB79", "#000000", "#FBF7AE", "#6A6AFF"]


def mosaic_html(cols=26, rows=8):
    """Illustrative coastal-city transect: dense core -> open -> sparse -> vegetation, sea on the right."""
    import math
    cells = []
    for r in range(rows):
        for c in range(cols):
            h = (c * 7919 + r * 104729) % 97  # deterministic jitter
            d = math.hypot((c - 9) / 1.3, (r - 3.5))
            if c >= cols - 3:
                k = 16                                   # G water
            elif c == cols - 4:
                k = 15                                   # F sand (beach)
            elif 15 <= c <= 17 and r >= 6:
                k = 9                                    # 10 heavy industry
            elif d < 1.6:
                k = 0 if h < 35 else 1                   # 1/2 compact high/mid
            elif d < 3.2:
                k = 1 if h < 30 else 2                   # 2/3
            elif d < 5:
                k = (2, 5, 7, 3)[h % 4]                  # 3/6/8/4
            elif d < 7:
                k = (5, 5, 8, 4, 6)[h % 5]               # 6/9/5/7
            elif d < 8.5:
                k = (8, 13, 11)[h % 3]                   # 9/D/B
            else:
                k = (10, 13, 12, 11)[h % 4]              # A/D/C/B
            cells.append(f'<i data-c="{k}" style="background:{LCZ_COLORS[k]}"></i>')
    return "".join(cells)


R_CODE = ('<span class="k">library</span>(LCZ4r)\n\n'
          'lcz <span class="c">&lt;-</span> <span class="f">lcz_get_map</span>(city = <span class="s">"Natal"</span>)\n'
          '<span class="f">lcz_plot_map</span>(lcz)')
PY_CODE = ('<span class="k">from</span> LCZ4py <span class="k">import</span> lcz_get_map, lcz_plot_map\n\n'
           'lcz = <span class="f">lcz_get_map</span>(city=<span class="s">"Natal"</span>, isave_map=<span class="k">True</span>)\n'
           '<span class="f">lcz_plot_map</span>(lcz).show()')


def apply_copy(tpl):
    """Text revisions from tools/landing/copy.py (English markup + T dict)."""
    import html as _html, runpy
    edits = runpy.run_path(str(ENH / "copy.py"))["EDITS"]
    for key, langs in edits.items():
        for lang, text in langs.items():
            if lang == "en":
                pat = rf'(data-t="{key}"[^>]*>)[^<]*(<)'
                rep = lambda m, t=_html.escape(text, quote=False): m.group(1) + t + m.group(2)
                tpl, n = re.subn(pat, rep, tpl, count=1)
            else:
                start = tpl.find(f"\n  {lang}: {{")
                end = tpl.find("\n  }", start)
                seg, n = re.subn(rf'(\b{key}: )"(?:[^"\\]|\\.)*"',
                                 lambda m, t=json.dumps(text, ensure_ascii=False): m.group(1) + t,
                                 tpl[start:end], count=1)
                if start >= 0:
                    tpl = tpl[:start] + seg + tpl[end:]
            if not n:
                print(f"warning: copy edit {key}/{lang} found no target (text changed in the design?)")
    return tpl


def patch_template(tpl):
    """Insert the enhancement markup. Each anchor must exist exactly once, so a
    redesigned export fails loudly here instead of silently losing features."""
    def sub(pattern, repl, count=1):
        nonlocal tpl
        new, n = re.subn(pattern, repl, tpl, count=count)
        assert n == count, f"anchor not found ({n}/{count}): {pattern[:70]}"
        tpl = new

    def logo(tool, size=""):
        f, wide = LOGOS[tool]
        cls = " ".join(x for x in ("tool-logo", size, "wide" if wide else "") if x)
        return f'<img src="{OUT}/logos/{f}" alt="" class="{cls}">'

    # topbar: dark-mode toggle + mobile menu, before the GitHub icon
    sub(r'(<a href="https://github.com/ByMaxAnjos" target="_blank" rel="noopener" title="GitHub")',
        '<button type="button" class="lcz-iconbtn lcz-theme" data-e-label="theme" aria-label="Toggle dark mode">☾</button>'
        '<button type="button" class="lcz-iconbtn lcz-menu" data-e-label="menu" aria-label="Menu">☰</button>\\1')
    # logos on the "Start here" cards and on each tool block
    for i, tool in enumerate(["r", "py", "studio", "qgis", "platform"], 1):
        sub(rf'(<div data-t="s{i}_q")', logo(tool, "sm") + r"\1")
    for tool, title in [("r", "LCZ4r"), ("py", "LCZ4py"), ("studio", "LCZ Studio"),
                        ("qgis", "LCZ4r-QGIS"), ("platform", "Interactive Urban Climate Platform")]:
        sub(rf'(<h3 [^>]*>{re.escape(title)}</h3>)', logo(tool) + r"\1")
    # hero: interactive LCZ mosaic + facts strip
    hero = ('<div class="lcz-demo"><div class="lcz-mosaic" role="img" aria-label="Illustrative LCZ transect">'
            + mosaic_html() + '</div><div class="lcz-demo-cap"><span class="lcz-demo-pick" aria-live="polite"></span>'
            '<span data-e="demo_hint">Illustrative LCZ transect of a coastal city · hover or tap a cell</span></div></div>'
            '<div class="lcz-stats">'
            '<div><strong>5</strong><span data-e="st_tools">implementations</span></div>'
            '<div><strong>17</strong><span data-e="st_classes">LCZ classes</span></div>'
            '<div><strong>34</strong><span data-e="st_params">morphological parameters</span></div>'
            '<div><strong data-stars="">–</strong><span data-e="st_stars">GitHub stars</span></div></div>')
    sub(r'(</div>\s*</section>\s*<section id="start")', hero + r"\1")
    # "Start here": same task in every tool
    tabs = ('<div class="lcz-tabs-wrap">'
            '<div data-e="tabs_eye" style="font-size:13px;font-weight:600;color:#0b6b46">The same task in each tool</div>'
            '<h3 data-e="tabs_title">Download and map the LCZs of Natal</h3>'
            '<div class="lcz-tabs"><div class="lcz-tabs-head" role="tablist">'
            '<button type="button" role="tab" aria-selected="true" data-tab="r">R</button>'
            '<button type="button" role="tab" aria-selected="false" data-tab="py">Python</button>'
            '<button type="button" role="tab" aria-selected="false" data-tab="qgis">QGIS</button>'
            '<button type="button" role="tab" aria-selected="false" data-tab="studio">LCZ Studio</button>'
            '<button type="button" class="lcz-copy" data-e="copy">Copy</button></div>'
            f'<pre class="lcz-panel" data-panel="r">{R_CODE}</pre>'
            f'<pre class="lcz-panel" data-panel="py" hidden="hidden">{PY_CODE}</pre>'
            '<ol class="lcz-panel" data-panel="qgis" hidden="hidden"><li data-e="q1"></li><li data-e="q2"></li>'
            '<li data-e="q3"></li><li data-e="q4"></li></ol>'
            '<ol class="lcz-panel" data-panel="studio" hidden="hidden"><li data-e="s1"></li><li data-e="s2"></li>'
            '<li data-e="s3"></li></ol></div></div>')
    sub(r'(</div>\s*</section>\s*<section id="ecosystem")', tabs + r"\1")
    return tpl


EARLY_JS = ("(function(){try{var d=document.documentElement,"
            "p=new URLSearchParams(location.search).get('lang');"
            "if(p&&/^(en|pt|es|zh)$/.test(p))localStorage.setItem('lcz4e-lang',p);"
            "var s=localStorage.getItem('lcz4e-theme');"
            "if(s?s==='dark':matchMedia('(prefers-color-scheme: dark)').matches)d.classList.add('dark')}catch(e){}})();")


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
    tpl = apply_copy(tpl)
    tpl = patch_template(tpl)
    tpl = re.sub(r"<img (?![^>]*loading=)", '<img loading="lazy" decoding="async" ', tpl)

    # tool logos: SVG as-is, rasters shrunk to 2x their display height
    (OUT / "logos").mkdir()
    for f in (ENH / "logos").iterdir():
        if f.suffix == ".svg":
            shutil.copy(f, OUT / "logos" / f.name)
        else:
            im = Image.open(f)
            im.thumbnail((10_000, 100))
            im.save(OUT / "logos" / f.name, optimize=True)
    for f in ("enhance.css", "enhance.js"):
        shutil.copy(ENH / f, OUT / f)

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
<script>window.__resources = {json.dumps(resources)};</script>
<script>{EARLY_JS}</script>
<link rel="stylesheet" href="{OUT}/enhance.css">
<script src="{OUT}/enhance.js" defer></script>"""
    tpl = tpl.replace("<html>", '<html lang="en">', 1)
    tpl = tpl.replace('<meta name="viewport" content="width=device-width, initial-scale=1">',
                      '<meta name="viewport" content="width=device-width, initial-scale=1">' + head, 1)
    Path("index.html").write_text(tpl, encoding="utf-8")

    total = sum(f.stat().st_size for f in OUT.rglob("*") if f.is_file())
    print(f"index.html {Path('index.html').stat().st_size/1024:.0f} KB, "
          f"{OUT}/ {total/1024:.0f} KB in {len(list(OUT.iterdir()))} files")


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "dev/landing-bundled.html")
