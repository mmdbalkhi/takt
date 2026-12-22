#!/usr/bin/env python3
"""YATL logo, themed icons and Android launcher files. Std lib only.

Usage: python3 yatl.py [output_dir] [--theme kashi-light]
"""
import argparse
from pathlib import Path

BG, INK, GREEN, GRID = "#f5f1e6", "#202a25", "#557a62", "#c4c3b7"


def stroke(d, color=INK, width=7):
    return dict(d=d, stroke=color, width=width, fill=None)


def circle(cx, cy, r, color=INK, width=5, fill=None):
    d = f"M{cx - r},{cy}a{r},{r} 0 1,0 {2 * r},0a{r},{r} 0 1,0 {-2 * r},0Z"
    return dict(d=d, stroke=color if width else None, width=width, fill=fill)


def oval(cx, cy, rx, ry):
    d = f"M{cx - rx},{cy}a{rx},{ry} 0 1,0 {2 * rx},0a{rx},{ry} 0 1,0 {-2 * rx},0Z"
    return dict(d=d, stroke=None, width=0, fill=INK)


# The C-shaped creature (used in both the logo and the app icon)
MASCOT = [
    stroke("M595,199C565,177 530,173 495,174C400,177 330,220 330,295"
           "C330,355 375,393 445,393C515,392 565,365 595,325"
           "C565,338 530,344 495,344C430,344 387,322 387,286"
           "C387,250 430,230 481,230C530,231 570,243 600,265"),
    stroke("M359,208C390,184 435,170 478,174", width=3.5),
    stroke("M362,370C390,398 440,408 486,397", width=3.5),
    # legs and feet
    stroke("M365,367C345,388 332,398 310,398M297,387L310,398L308,413"),
    stroke("M425,391C420,412 412,428 397,434M382,432L397,434L393,447"),
    stroke("M535,385C539,408 550,425 566,431M580,425L566,431L567,445"),
    stroke("M570,359C595,375 610,390 626,386M638,374L626,386L624,401"),
    # face
    stroke("M449,255L467,250M507,247L525,252", width=3.5),
    stroke("M469,316Q490,323 508,313", width=3.5),
    oval(462, 279, 10, 13),
    oval(515, 276, 10, 13),
]

# State-machine decoration (full logo only)
DECOR = [
    stroke("M130,110H830M130,610H830M170,90V125M790,90V125"
           "M170,595V625M790,595V625", GRID, 3),
    # arrows
    stroke("M245,294C200,250 192,205 220,180", GREEN, 6),
    stroke("M188,162L227,184L213,204", GREEN, 7),
    stroke("M741,185C772,218 770,260 730,295", GREEN, 6),
    stroke("M746,248L728,296L778,286", GREEN, 8),
    stroke("M702,441C660,492 600,515 553,496", GREEN, 6),
    stroke("M598,487L546,494L580,531", GREEN, 8),
    stroke("M274,335Q298,323 320,327", INK, 3.5),
    stroke("M302,309L323,328L295,336", GREEN, 4),
    # states
    circle(228, 151, 34, fill=BG),
    circle(228, 151, 7, width=0, fill=INK),
    circle(744, 151, 34, fill=BG),
    circle(744, 151, 7, width=0, fill=INK),
    circle(735, 448, 34, GREEN, fill=BG),
    circle(735, 448, 12, GREEN, 4),
]

SERIF = "'DejaVu Serif','Noto Serif','STIX Two Text','Cambria Math',Georgia,serif"
MONO = "'Courier Prime','Courier New',Courier,monospace"


def svg_path(s):
    return (f'<path d="{s["d"]}" fill="{s["fill"] or "none"}" '
            f'stroke="{s["stroke"] or "none"}" stroke-width="{s["width"]}" '
            'stroke-linecap="round" stroke-linejoin="round"/>')


def svg_text(x, y, text, size, color, font, spacing=0, style="normal"):
    return (f'<text x="{x + spacing / 2}" y="{y}" font-family="{font}" '
            f'font-size="{size}" fill="{color}" letter-spacing="{spacing}" '
            f'font-style="{style}" text-anchor="middle">{text}</text>')


def full_logo():
    orbit = (f'<circle cx="480" cy="310" r="205" fill="none" stroke="{GRID}" '
             'stroke-width="3.5" stroke-dasharray="2 10" stroke-linecap="round"/>')
    formula = "∃ t ∈ T : ¬ done(t)"
    body = [f'<rect width="960" height="720" fill="{BG}"/>', orbit]
    body += [svg_path(s) for s in DECOR + MASCOT]
    body += [
        svg_text(228, 104, "TODO", 17, GREEN, MONO),
        svg_text(744, 104, "DOING", 17, GREEN, MONO),
        svg_text(735, 502, "DONE", 17, GREEN, MONO),
        svg_text(279, 360, "δ", 16, GREEN, SERIF),
        svg_text(674, 338, "q ∈ Q", 17, GREEN, SERIF),
        svg_text(480, 555, formula, 31, INK, SERIF, style="italic"),
        svg_text(480, 640, "YATL", 78, INK, SERIF, spacing=5),
        svg_text(480, 676, "YET ANOTHER TASK LIST", 17, GREEN, MONO, spacing=2),
    ]
    return ('<svg xmlns="http://www.w3.org/2000/svg" width="960" height="720" '
            'viewBox="0 0 960 720">\n' + "\n".join(body) + "\n</svg>\n")


BODY = [
    stroke("M595,199C565,177 530,173 495,174C400,177 330,220 330,295"
           "C330,355 375,393 445,393C515,392 565,365 595,325"
           "C565,338 530,344 495,344C430,344 387,322 387,286"
           "C387,250 430,230 481,230C530,231 570,243 600,265", width=18),
    stroke("M370,375L325,412M445,393L425,435M520,390L540,435"
           "M575,355L625,388", width=18),
    stroke("M469,314Q490,325 510,312", width=9),
    oval(460, 280, 13, 17),
    oval(518, 277, 13, 17),
]

# Monoline rounded "YATL", 208 x 55, starting at (152, 315)
LETTERS = stroke("M152,315L172,341L192,315M172,341V370"
                 "M208,370L228,315L248,370M216,350H240"
                 "M264,315H304M284,315V370"
                 "M324,315V370H360", width=13)


def recolor(shape, color):
    new = dict(shape)
    for key in ("stroke", "fill"):
        if new[key]:
            new[key] = color
    return new


# key: (swatchBg, swatchInk, swatchAccent)
THEMES = {
    "classic-light": (BG, INK, INK),
    "classic-dark":  ("#1d2430", "#d5dde8", "#d5dde8"),
    "kashi-light": ("#EEF2F7", "#212C3B", "#245A8E"),
    "kashi-dark":  ("#1D2430", "#E2E7EC", "#7EB0DC"),
    "kavir-light": ("#F5EFE6", "#2E2922", "#23696B"),
    "kavir-dark":  ("#26231F", "#EAE3D9", "#89B6B2"),
    "anar-light":  ("#F6EEEF", "#2E2027", "#8F3F5B"),
    "anar-dark":   ("#261C22", "#ECE2E3", "#D28B9D"),
    "goy-light":   ("#F1F6F5", "#1E2D2F", "#1B6E73"),
    "goy-dark":    ("#1D282A", "#DCE7E5", "#8FD3C8"),
}


def icon(theme, wordmark=False):
    bg, ink, accent = THEMES[theme]
    scale, cy = (0.6, 220) if wordmark else (0.82, 256)
    body, legs, *face = BODY
    creature = "".join(svg_path(s) for s in
                       [recolor(legs, accent), recolor(body, ink)]
                       + [recolor(s, ink) for s in face])
    art = (f'<g transform="translate({256 - 468 * scale:.1f} '
           f'{cy - 309 * scale:.1f}) scale({scale})">{creature}</g>')
    if wordmark:
        art += svg_path(recolor(LETTERS, accent))
    return ('<svg xmlns="http://www.w3.org/2000/svg" width="512" height="512" '
            f'viewBox="0 0 512 512"><rect width="512" height="512" fill="{bg}"/>'
            f'{art}</svg>\n')


# Fit the mascot inside Android's 66dp safe circle on a 108dp canvas
SCALE = 0.165
TX, TY = 54 - 468 * SCALE, 54 - 309 * SCALE


def vector_drawable(theme):
    _, ink, accent = THEMES[theme]
    body, legs, *face = BODY
    shapes = [recolor(legs, accent)] + [recolor(s, ink) for s in [body, *face]]
    paths = []
    for s in shapes:
        attrs = [f'android:pathData="{s["d"]}"']
        if s["fill"]:
            attrs.append(f'android:fillColor="{s["fill"]}"')
        if s["stroke"]:
            attrs += [f'android:strokeColor="{s["stroke"]}"',
                      f'android:strokeWidth="{s["width"]}"',
                      'android:strokeLineCap="round"',
                      'android:strokeLineJoin="round"']
        paths.append("    <path " + " ".join(attrs) + "/>")
    return ('<vector xmlns:android="http://schemas.android.com/apk/res/android"\n'
            '    android:width="108dp" android:height="108dp"\n'
            '    android:viewportWidth="108" android:viewportHeight="108">\n'
            f'  <group android:scaleX="{SCALE}" android:scaleY="{SCALE}"\n'
            f'      android:translateX="{TX:.2f}" android:translateY="{TY:.2f}">\n'
            + "\n".join(paths) + "\n  </group>\n</vector>\n")


ADAPTIVE = """<adaptive-icon xmlns:android="http://schemas.android.com/apk/res/android">
    <background android:drawable="@color/ic_launcher_background"/>
    <foreground android:drawable="@drawable/ic_launcher_foreground"/>
    <monochrome android:drawable="@drawable/ic_launcher_foreground"/>
</adaptive-icon>
"""

def main():
    parser = argparse.ArgumentParser(description="Generate YATL logo assets.")
    parser.add_argument("out", nargs="?", default="out", type=Path)
    parser.add_argument("--theme", default="kashi-light", choices=THEMES,
                        help="theme for the Android launcher icon")
    args = parser.parse_args()

    colors = ('<resources>\n    <color name="ic_launcher_background">'
              f'{THEMES[args.theme][0]}</color>\n</resources>\n')
    files = {
        "yatl_logo.svg": full_logo(),
        "res/drawable/ic_launcher_foreground.xml": vector_drawable(args.theme),
        "res/mipmap-anydpi-v26/ic_launcher.xml": ADAPTIVE,
        "res/values/ic_launcher_background.xml": colors,
    }
    for theme in THEMES:
        files[f"themes/{theme}.svg"] = icon(theme)
        files[f"themes/{theme}-wordmark.svg"] = icon(theme, wordmark=True)

    for name, content in files.items():
        path = args.out / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
        print("wrote", path)


if __name__ == "__main__":
    main()
