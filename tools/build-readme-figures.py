#!/usr/bin/env python3
"""Draw the README figures: man/figures/logo.png and man/figures/workflow.gif.

Needs Pillow, Playwright for Python and Google Chrome. From the repository root:

    python3 tools/build-readme-figures.py            # both figures
    python3 tools/build-readme-figures.py logo       # one figure
    python3 tools/build-readme-figures.py stills DIR # each held frame as a PNG

The GIF makes one pass through the workflow. Keep its steps in line with
stable_dependency_schedule(), process_program_component() and run_bundle_pipeline() in R/orchestrate.R.
"""
import io
import math
import sys
from collections import Counter
from pathlib import Path

from PIL import Image
from playwright.sync_api import sync_playwright

OUT = Path(__file__).resolve().parent.parent / "man" / "figures"
W, H, SCALE = 1000, 742, 1.2
FONT = "'Avenir Next', 'Segoe UI', 'Helvetica Neue', Arial, sans-serif"
MONO = "Menlo, Consolas, 'DejaVu Sans Mono', monospace"

BG, PANEL, PANEL_ON = "#0d1728", "#13213a", "#1d4168"
LINE, LINE_ON = "#34486a", "#7fd4ee"
TEXT, MUTED, DARK = "#f2f6fc", "#a9bad4", "#0d1728"
CODE, AI, BAD, GOOD = "#7fd4ee", "#f7bd4b", "#ff8073", "#79dc9c"
NODE = "#0f1c32"

# ---- Scene ------------------------------------------------------------------
# id: (x, y, width, height, title, subtitle, kind)
NODES = {
    "sas":     (24, 50, 138, 62, "SAS programs", "and macros", "file"),
    "pre":     (196, 50, 138, 62, "Preflight", "checks sources", "code"),
    "map":     (388, 96, 178, 62, "Find dependencies", "from SAS sources", "code"),
    "order":   (590, 96, 158, 62, "Set the order", "dependencies first", "code"),
    "next":    (784, 96, 166, 62, "Programs left?", "coordinator", "gate"),
    "trans":   (48, 288, 158, 62, "AI translator", "writes R", "ai"),
    "checks":  (238, 288, 158, 62, "Code checks", "fixed rules", "code"),
    "review":  (428, 288, 158, 62, "AI reviewer", "R against SAS", "ai"),
    "run":     (618, 288, 158, 62, "Run R", "test run", "code"),
    "gate":    (812, 288, 138, 62, "Passed?", "", "gate"),
    "fix":     (428, 384, 158, 62, "AI fixer", "limited rounds", "ai"),
    "final":   (24, 548, 138, 62, "AI reviewer", "open reviews", "ai"),
    "study":   (222, 548, 158, 62, "Run full study", "in order", "code"),
    "outputs": (412, 548, 158, 62, "Check outputs", "and references", "code"),
    "sgate":   (600, 548, 124, 62, "Passed?", "", "gate"),
    "sreview": (222, 634, 158, 46, "AI reviewer", "", "ai"),
    "sfix":    (412, 634, 158, 46, "AI fixer", "", "ai"),
    "report":  (860, 540, 116, 78, "Report", "R and outputs", "file"),
}
# Boxes: one for each graph. id: (x, y, width, height, number, title, subtitle)
BOXES = {
    "deps":    (372, 18, 604, 176, "1", "Dependency graph", "which program is ready next"),
    "program": (24, 234, 952, 226, "2", "Program graph", "for each program and called macro"),
    "whole":   (198, 496, 550, 198, "3", "Study graph", "all programs together"),
}
EDGES = {
    "sas-pre":       [(162, 81), (196, 81)],
    "pre-map":       [(334, 81), (353, 81), (353, 127), (388, 127)],
    "map-order":     [(566, 127), (590, 127)],
    "order-next":    [(748, 127), (784, 127)],
    "next-trans":    [(828, 158), (828, 214), (11, 214), (11, 319), (48, 319)],
    "trans-checks":  [(206, 319), (238, 319)],
    "checks-review": [(396, 319), (428, 319)],
    "review-run":    [(586, 319), (618, 319)],
    "run-gate":      [(776, 319), (812, 319)],
    "gate-fix":      [(881, 350), (881, 415), (586, 415)],
    "fix-checks":    [(428, 415), (317, 415), (317, 350)],
    "gate-next":     [(905, 288), (905, 158)],
    "next-final":    [(950, 127), (988, 127), (988, 478), (93, 478), (93, 548)],
    "final-study":   [(162, 579), (222, 579)],
    "study-outputs": [(380, 579), (412, 579)],
    "outputs-sgate": [(570, 579), (600, 579)],
    "sgate-sfix":    [(662, 610), (662, 657), (570, 657)],
    "sfix-sreview":  [(412, 657), (380, 657)],
    "sreview-study": [(301, 634), (301, 610)],
    "sgate-report":  [(724, 579), (860, 579)],
}
# text, x, y, anchor
EDGE_LABELS = [
    ("yes: next ready program or macro", 234, 207, "middle"),
    ("no", 963, 118, "middle"),
    ("yes, or repair limit reached", 894, 272, "end"), ("no", 892, 374, "start"),
    ("yes, limit", 803, 550, "middle"), ("reached, or", 803, 568, "middle"),
    ("no supported", 803, 601, "middle"), ("fix", 803, 619, "middle"),
    ("no", 673, 634, "start"), ("if supported by SAS", 658, 679, "middle"),
]


def esc(s):
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def text(x, y, s, size, fill, weight=500, anchor="start", font=FONT):
    return (f'<text x="{x}" y="{y}" font-family="{font}" font-size="{size}" '
            f'font-weight="{weight}" fill="{fill}" text-anchor="{anchor}">{esc(s)}</text>')


def rounded(points, r=10):
    d = f"M{points[0][0]},{points[0][1]}"
    for a, b, c in zip(points, points[1:], points[2:]):
        def toward(p, q):
            n = math.dist(p, q)
            k = min(r, n / 2) / n
            return p[0] + (q[0] - p[0]) * k, p[1] + (q[1] - p[1]) * k
        p, q = toward(b, a), toward(b, c)
        d += f"L{p[0]:.1f},{p[1]:.1f}Q{b[0]},{b[1]} {q[0]:.1f},{q[1]:.1f}"
    return d + f"L{points[-1][0]},{points[-1][1]}"


def along(points, t):
    lengths = [math.dist(a, b) for a, b in zip(points, points[1:])]
    left = t * sum(lengths)
    for (a, b), n in zip(zip(points, points[1:]), lengths):
        if left <= n:
            return a[0] + (b[0] - a[0]) * left / n, a[1] + (b[1] - a[1]) * left / n
        left -= n
    return points[-1]


def arrow(points, color, width):
    (x0, y0), (x1, y1) = points[-2:]
    n = math.dist((x0, y0), (x1, y1))
    ux, uy = (x1 - x0) / n, (y1 - y0) / n
    base = (x1 - ux * 9, y1 - uy * 9)
    head = f"{x1},{y1} {base[0] - uy * 5.5},{base[1] + ux * 5.5} {base[0] + uy * 5.5},{base[1] - ux * 5.5}"
    return (f'<path d="{rounded(points[:-1] + [base])}" fill="none" stroke="{color}" stroke-width="{width}"/>'
            f'<polygon points="{head}" fill="{color}"/>')


def mark(x, y, ok):
    color = GOOD if ok else BAD
    path = "M-5,0L-1.5,4L5.5,-4" if ok else "M-4,-4L4,4M4,-4L-4,4"
    return (f'<g transform="translate({x},{y})"><circle r="12" fill="{color}" stroke="{BG}" stroke-width="3"/>'
            f'<path d="{path}" fill="none" stroke="{DARK}" stroke-width="2.6" stroke-linecap="round"/></g>')


def draw(s):
    """SVG for one state: active box/node/edge, marks, caption."""
    o = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">',
         f'<rect width="{W}" height="{H}" fill="{BG}"/>']
    for key, (x, y, w, h, num, title, sub) in BOXES.items():
        on = s.get("box") == key
        edge = LINE_ON if on else LINE
        o.append(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="14" fill="{PANEL_ON if on else PANEL}" '
                 f'stroke="{edge}" stroke-width="{3 if on else 1.5}"/>')
        o.append(f'<circle cx="{x + 28}" cy="{y + 26}" r="13" fill="{edge}"/>')
        o.append(text(x + 28, y + 32, num, 17, DARK if on else TEXT, 700, "middle"))
        o.append(f'<text x="{x + 50}" y="{y + 33}" font-family="{FONT}" font-size="20" font-weight="700" fill="{TEXT}">'
                 f'{title}<tspan dx="12" font-size="16" font-weight="500" fill="{TEXT if on else MUTED}">{sub}</tspan></text>')
    for key, pts in EDGES.items():
        on = s.get("edge") == key
        o.append(arrow(pts, s.get("tone", LINE_ON) if on else "#5d7398", 3.5 if on else 2))
    for label, x, y, anchor in EDGE_LABELS:
        o.append(text(x, y, label, 15, MUTED, 500, anchor))

    for key, (x, y, w, h, title, sub, kind) in NODES.items():
        on = s.get("node") == key
        color = {"ai": AI, "code": CODE, "gate": CODE, "file": "#c8d4e6"}[kind]
        if on and key in s.get("marks", {}):
            color = GOOD if s["marks"][key] else BAD
        fill, ink, ink2 = (color, DARK, DARK) if on else (NODE, TEXT, MUTED)
        rx = h / 2 if kind == "gate" else 10
        dash = ' stroke-dasharray="6 5"' if kind == "file" and not on else ""
        o.append(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{rx}" fill="{fill}" stroke="{color}" stroke-width="2"{dash}/>')
        cy = y + h / 2
        o.append(text(x + w / 2, cy + (6 if not sub else -2), title, 17.5, ink, 700, "middle"))
        if sub:
            o.append(text(x + w / 2, cy + 19, sub, 15, ink2, 500, "middle"))
        if key in s.get("marks", {}):
            o.append(mark(x + w - 6, y + 3, s["marks"][key]))

    # Legend
    for x, color, label in ((24, AI, "AI role"), (124, CODE, "package code")):
        o.append(f'<rect x="{x}" y="146" width="16" height="16" rx="4" fill="{NODE}" stroke="{color}" stroke-width="2.5"/>')
        o.append(text(x + 24, 160, label, 15, MUTED))

    if "dot" in s:
        x, y = s["dot"]
        o.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="8" fill="{s.get("tone", LINE_ON)}" stroke="{BG}" stroke-width="2.5"/>')
    o.append(text(W / 2, 725, s.get("caption", ""), 20, TEXT, 600, "middle"))
    return "".join(o) + "</svg>"


# ---- Story ------------------------------------------------------------------
def story():
    """Return (state, milliseconds) pairs: short moves along edges, then held nodes."""
    frames = []
    s = {}

    def go(edge, ms, caption=None, box=None, ok=None):
        """Move along an edge, then hold on its target. ok marks a pass or a problem."""
        tone = {True: GOOD, False: BAD, None: LINE_ON}[s.get("ok")]
        length = sum(math.dist(a, b) for a, b in zip(EDGES[edge], EDGES[edge][1:]))
        steps = min(9, 3 + int(length / 150))
        for i in range(1, steps + 1):
            frames.append(({**s, "node": None, "marks": {}, "edge": edge, "tone": tone,
                            "dot": along(EDGES[edge], i / (steps + 1))}, 60))
        node = edge.split("-")[1]
        s.update(node=node, box=box, ok=ok, marks={} if ok is None else {node: ok})
        if caption:
            s["caption"] = caption
        frames.append((dict(s), round(ms * 0.85, -1)))

    s.update(caption="How sas2r works: three connected graphs")
    frames.append((dict(s), 1500))
    s.update(node="sas", caption="Preflight checks the SAS programs, macros and inputs")
    frames.append((dict(s), 800))
    go("sas-pre", 1200)
    go("pre-map", 1200, "Graph 1 finds dependencies and sets the order", "deps")
    go("map-order", 900, box="deps")
    go("order-next", 1500, "The next program with its dependencies ready goes to graph 2", "deps")
    go("next-trans", 1300, "Graph 2 writes, checks, reviews and runs the R code", "program")
    for edge in ("trans-checks", "checks-review", "review-run"):
        go(edge, 940, box="program")
    go("run-gate", 1200, "A problem sends the code to the AI fixer", "program", False)
    go("gate-fix", 1500, box="program")
    go("fix-checks", 940, "The repaired code goes through the same steps again", "program")
    go("checks-review", 940, box="program")
    go("review-run", 940, box="program")
    go("run-gate", 1200, "The code passes, so the next program can start", "program", True)
    go("gate-next", 2000, "This repeats for every program and called macro", "deps")
    go("next-final", 1500, "When none are left, any open review is completed")
    go("final-study", 1400, "Graph 3 runs the whole study and checks its outputs", "whole")
    go("study-outputs", 1200, box="whole")
    go("outputs-sgate", 900, "Repairs must be supported by the SAS source", "whole", False)
    go("sgate-sfix", 1400, box="whole")
    go("sfix-sreview", 1100, "The change is reviewed, then the study runs again", "whole")
    go("sreview-study", 900, box="whole")
    go("study-outputs", 940, box="whole")
    go("outputs-sgate", 1200, "The outputs pass their checks", "whole", True)
    go("sgate-report", 3500, "You get the R code, outputs and a report of what passed and what needs attention")
    return frames


# ---- Logo -------------------------------------------------------------------
def logo_svg(width=480):
    """Hex sticker: a SAS statement end, an R pipe and the repair loop."""
    w, h = 518, 600
    def hexagon(inset):
        cx, cy, r = w / 2, h / 2, h / 2 - inset
        return " ".join(f"{cx + r * math.sin(math.pi / 3 * k):.1f},{cy - r * math.cos(math.pi / 3 * k):.1f}" for k in range(6))
    lx, rx, y = 154, 364, 236
    return f'''<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{round(width * h / w)}" viewBox="0 0 {w} {h}">
<polygon points="{hexagon(2)}" fill="{CODE}"/>
<polygon points="{hexagon(20)}" fill="{BG}"/>
<path d="M{lx + 62},{y}H{rx - 78}" stroke="{TEXT}" stroke-width="10"/>
<polygon points="{rx - 62},{y} {rx - 86},{y - 16} {rx - 86},{y + 16}" fill="{TEXT}"/>
<path d="M{rx},{y + 62}C{rx - 14},{y + 132} {lx + 14},{y + 132} {lx + 3},{y + 84}" fill="none" stroke="{GOOD}" stroke-width="8" stroke-dasharray="17 11"/>
<polygon points="{lx},{y + 62} {lx - 13},{y + 89} {lx + 18},{y + 85}" fill="{GOOD}"/>
<circle cx="{lx}" cy="{y}" r="57" fill="{AI}"/>
<circle cx="{rx}" cy="{y}" r="57" fill="{CODE}"/>
{text(lx, y + 22, ";", 92, DARK, 700, "middle", MONO)}
<path d="M{rx - 24},{y - 27}V{y + 27}M{rx - 6},{y - 24}L{rx + 27},{y}L{rx - 6},{y + 24}" fill="none" stroke="{DARK}" stroke-width="11" stroke-linejoin="round" stroke-linecap="round"/>
<text x="{w / 2}" y="456" font-family="{FONT}" font-size="118" font-weight="700" text-anchor="middle" fill="{TEXT}">sas<tspan fill="{AI}">2</tspan>r</text>
</svg>'''


# ---- Output -----------------------------------------------------------------
class Renderer:
    def __init__(self, play, width, height, scale):
        self.browser = play.chromium.launch(channel="chrome")
        self.page = self.browser.new_page(viewport={"width": width, "height": height}, device_scale_factor=scale)
        self.page.set_content("<style>body{margin:0;background:transparent}svg{display:block}</style><div></div>")

    def __call__(self, svg):
        self.page.eval_on_selector("div", "(e, v) => { e.innerHTML = v }", svg)
        return Image.open(io.BytesIO(self.page.screenshot(omit_background=True))).convert("RGBA")


def build_logo(play):
    Renderer(play, 480, 556, 1)(logo_svg()).save(OUT / "logo.png", optimize=True)


def build_gif(play):
    render = Renderer(play, W, H, SCALE)
    frames, durations = [], []
    for state, ms in story():
        frames.append(render(draw(state)).convert("RGB"))
        durations.append(ms)
    # One palette for every frame: the drawing is flat, so its most common
    # colours are the exact ones used, plus their main edge blends.
    counts = Counter()
    for frame in frames:
        counts.update({color: n for n, color in frame.getcolors(1 << 24)})
    colors = [c for c, _ in counts.most_common(128)]
    palette = Image.new("P", (1, 1))
    palette.putpalette([v for c in colors for v in c])
    flat = [f.quantize(palette=palette, dither=Image.Dither.NONE) for f in frames]
    flat[0].save(OUT / "workflow.gif", save_all=True, append_images=flat[1:], duration=durations, loop=0, optimize=True)
    print(f"workflow.gif: {len(frames)} frames, {sum(durations) / 1000:.1f} s, "
          f"{(OUT / 'workflow.gif').stat().st_size / 1024:.0f} KB")


def build_stills(play, folder):
    render = Renderer(play, W, H, 1)
    Path(folder).mkdir(parents=True, exist_ok=True)
    for i, (state, ms) in enumerate(story()):
        if ms >= 450 or "dot" in state and i % 9 == 0:
            render(draw(state)).save(Path(folder) / f"{i:03d}.png")


if __name__ == "__main__":
    what = sys.argv[1] if len(sys.argv) > 1 else "all"
    OUT.mkdir(parents=True, exist_ok=True)
    with sync_playwright() as play:
        if what == "stills":
            build_stills(play, sys.argv[2])
        if what in ("all", "logo"):
            build_logo(play)
        if what in ("all", "gif"):
            build_gif(play)
