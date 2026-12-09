#!/usr/bin/env python3
"""Render terminal captures (text with ANSI SGR colours) as SVG images of a terminal window.

Usage: ansi2svg.py [--theme dark|light] [--cols N] [--rows N] [--title TEXT] CAPTURE.ansi [CAPTURE.ansi ...] IMAGE.svg
       ansi2svg.py --cast IMAGE.svg CAPTURE.ansi [CAPTURE.ansi ...]

The first form renders the captures, one after the other, in one still window --cols characters wide (default: the
longest line) showing at least --rows lines; a line longer than the window wraps, as it does in a terminal. The colours
are the documentation's night (--theme dark, the default) or day (--theme light).
The second form renders the captures as one animated terminal session, in the night colours: each command is typed,
then its output flows in, the window scrolling as a terminal does; the session restarts after a pause. The animation
is SMIL with discrete steps (no script), so it plays wherever the image is shown, a GitHub README included.
In both forms a line that opens with "$ " is a command, its prompt drawn in the accent, and the same captures give the
same bytes.

Used by scripts/docs_examples.sh for the runs marked "!image ID" and for the "!cast NAME ID ..." sessions, and by
scripts/gallery.sh for the gallery of the landing pages (light and dark): the images are generated, never edited by
hand. The font is the family's code face, IBM Plex Mono (the viewer's monospace when it is not installed).
Only the SGR sequences the examples write are interpreted (reset, bold, italics, underline, the 8 colours and their bright
variants); any other escape sequence is dropped.
"""

from __future__ import annotations

import argparse
import re
from html import escape

FONT = 14  # font size (px)
CHAR = 8.4  # width of a character (px): IBM Plex Mono advances 600/1000 em
LINE = 19  # line height (px)
PAD = 18  # padding around the text (px)
BAR = 32  # height of the title bar (px)
ROWS = 28  # rows of the window of a cast, at most
START = 0.6  # times of a cast (s): before the first prompt,
THINK = 0.5  # between a prompt and the first key,
KEY = 0.06  # between two keys,
ENTER = 0.4  # between the last key and the output,
FLOW = 0.03  # between two lines of output,
READ = 1.4  # after an output, plus
READ_LINE = 0.08  # for each of its lines,
HOLD = 4.0  # and after the last output, before the session restarts
COLUMNS = 64  # width of the window of a cast, at least (characters)
FAMILY = "'IBM Plex Mono',ui-monospace,SFMono-Regular,Menlo,Consolas,monospace"
THEMES = {  # the palettes of the FiNeR identity (docs/.vitepress/theme/custom.css): Aizome night and Aizome washi
    "dark": {
        "background": "#121620",  # --finer-ground
        "bar": "#1d212b",  # --finer-ground-raised
        "border": "#343842",  # --finer-line
        "ink": "#e9edf4",  # --finer-ink
        "dim": "#9ea2aa",  # --finer-ink-muted
        "dots": "#7e828a",  # --finer-mesh
        "accent": "#9db8ea",  # --finer-seal
        "sgr": ["#343842", "#e8a0a0", "#a8d0b0", "#e6cf98", "#9db8ea", "#c4b0e6", "#9cd2d8", "#e9edf4"],
    },
    "light": {
        "background": "#f0f0ee",  # --finer-ground-alt, the code blocks' ground
        "bar": "#e1e2e1",  # --finer-line
        "border": "#d3d4d3",  # --finer-line, a step darker: the window stands on the page
        "ink": "#151c2b",  # --finer-ink
        "dim": "#6a6e77",  # --finer-ink-muted
        "dots": "#8d9096",  # --finer-mesh
        "accent": "#2c4f8f",  # --finer-seal
        "sgr": ["#151c2b", "#a33a3a", "#2f6b3f", "#7a5c00", "#2c4f8f", "#6b4596", "#1f6670", "#6a6e77"],
    },
}
SGR = re.compile(r"\x1b\[([0-9;]*)m")
OTHER = re.compile(r"\x1b\[[0-9;?]*[A-Za-ln-z]")  # every escape sequence but SGR


def spans(line: str, theme: dict) -> list[tuple[str, dict[str, object]]]:
    """Split a line into (text, style) pieces."""
    style: dict[str, object] = {}
    pieces: list[tuple[str, dict[str, object]]] = []
    pos = 0
    for match in SGR.finditer(line):
        if match.start() > pos:
            pieces.append((line[pos : match.start()], dict(style)))
        for code in [int(c) for c in (match.group(1) or "0").split(";") if c]:
            if code == 0:
                style = {}
            elif code == 1:
                style["bold"] = True
            elif code == 3:
                style["italic"] = True
            elif code == 4:
                style["underline"] = True
            elif 30 <= code <= 37:
                style["fill"] = theme["sgr"][code - 30]
            elif 90 <= code <= 97:
                style["fill"] = theme["sgr"][code - 90]
        pos = match.end()
    if pos < len(line):
        pieces.append((line[pos:], dict(style)))
    return pieces


def wrap(line: str, cols: int) -> list[str]:
    """The rows a line takes in a window of cols characters (the SGR sequences carried over the breaks)."""
    rows, row, width, style = [], "", 0, ""
    for piece in re.split(f"({SGR.pattern})", line):
        if piece is None or piece == "":
            continue
        if SGR.fullmatch(piece):
            row += piece
            style = "" if piece in ("\x1b[m", "\x1b[0m") else style + piece
            continue
        for char in piece:
            if width == cols:
                rows.append(row)
                row, width = style, 0
            row += char
            width += 1
    return rows + [row]


def tspan(text: str, style: dict[str, object]) -> str:
    """One styled piece of text."""
    attributes = ""
    if "fill" in style:
        attributes += f' fill="{style["fill"]}"'
    if style.get("bold"):
        attributes += ' font-weight="bold"'
    if style.get("italic"):
        attributes += ' font-style="italic"'
    if style.get("underline"):
        attributes += ' text-decoration="underline"'
    return f"<tspan{attributes}>{escape(text)}</tspan>" if attributes else escape(text)


def body(line: str, command: bool, theme: dict) -> str:
    """The SVG text of one row: a command's prompt in the accent."""
    if command:
        return f'<tspan fill="{theme["accent"]}">$</tspan>{escape(SGR.sub("", line)[1:])}'
    return "".join(tspan(text, style) for text, style in spans(line, theme))


def render(captures: list[str], theme: dict, cols: int | None, rows: int, title: str) -> str:
    """The SVG of a still terminal window showing the captures."""
    lines = [OTHER.sub("", line) for capture in captures for line in capture.rstrip("\n").split("\n")]
    cols = cols or max(len(SGR.sub("", line)) for line in lines)
    screen: list[tuple[str, bool]] = []  # (row, is the first row of a command)
    for line in lines:
        for n, row in enumerate(wrap(line, cols)):
            screen.append((row, n == 0 and line.startswith("$ ")))
    w = round(2 * PAD + cols * CHAR)
    h = round(BAR + 2 * PAD + max(rows, len(screen)) * LINE - (LINE - FONT))
    label = escape(title or SGR.sub("", lines[0]).lstrip("$ "))
    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="{h}" viewBox="0 0 {w} {h}" role="img" '
        f'aria-label="{label}">',
        f"<title>{label}</title>",
        f'<rect x="0.5" y="0.5" width="{w - 1}" height="{h - 1}" rx="8" fill="{theme["background"]}" '
        f'stroke="{theme["border"]}"/>',
        f'<path d="M0.5 {BAR}V8.5a8 8 0 0 1 8-8h{w - 17}a8 8 0 0 1 8 8V{BAR}z" fill="{theme["bar"]}" '
        f'stroke="{theme["border"]}"/>',
        f'<circle cx="18" cy="16" r="6" fill="{theme["dots"]}"/><circle cx="38" cy="16" r="6" fill="{theme["dots"]}"/>'
        f'<circle cx="58" cy="16" r="6" fill="{theme["accent"]}"/>',
    ]
    if title:
        out.append(
            f'<text x="{w / 2:.1f}" y="21" text-anchor="middle" font-family="{FAMILY}" font-size="12" '
            f'fill="{theme["dim"]}">{escape(title)}</text>'
        )
    out.append(f'<text font-family="{FAMILY}" font-size="{FONT}" fill="{theme["ink"]}" xml:space="preserve">')
    for n, (row, command) in enumerate(screen):
        y = BAR + PAD + FONT + n * LINE - (LINE - FONT)
        out.append(f'<tspan x="{PAD}" y="{y}">{body(row, command, theme)}</tspan>')
    out.append("</text></svg>")
    return "\n".join(out) + "\n"


def steps(attribute: str, values: list[str], times: list[float], total: float) -> str:
    """An attribute taking each value from its time on, the session restarting after total seconds."""
    keys = ";".join(f"{t / total:.5f}" for t in times)
    return (
        f'<animate attributeName="{attribute}" values="{";".join(values)}" keyTimes="{keys}" '
        f'dur="{total:.2f}s" calcMode="discrete" repeatCount="indefinite"/>'
    )


def render_cast(captures: list[str], theme: dict) -> str:
    """The animated SVG of a session: the captures one after the other, each command typed."""
    scenes = [[OTHER.sub("", line) for line in capture.rstrip("\n").split("\n")] for capture in captures]
    lines = [line for scene in scenes for line in scene] + ["$ "]
    rows = min(ROWS, len(lines))
    w = round(2 * PAD + max([COLUMNS] + [len(SGR.sub("", line)) for line in lines]) * CHAR)
    h = round(BAR + 2 * PAD + rows * LINE - (LINE - FONT))
    # the timeline: when each line is shown, and when each command starts to be typed
    shown: list[float] = []
    typed: dict[int, float] = {}
    t = START
    for scene in scenes:
        typed[len(shown)] = t + THINK
        shown.append(t)
        t += THINK + (len(scene[0]) - 2) * KEY + ENTER
        for _ in scene[1:]:
            shown.append(t)
            t += FLOW
        t += READ + READ_LINE * (len(scene) - 1)
    shown.append(t)
    total = t + HOLD
    top = BAR + PAD - (LINE - FONT) - 1  # of the first row: the rows scrolled away are cut on a row boundary
    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="{h}" viewBox="0 0 {w} {h}">',
        f'<rect width="{w}" height="{h}" rx="8" fill="{theme["background"]}"/>',
        f'<circle cx="18" cy="16" r="6" fill="{theme["dots"]}"/><circle cx="38" cy="16" r="6" fill="{theme["dots"]}"/>',
        f'<circle cx="58" cy="16" r="6" fill="{theme["accent"]}"/>',
        f'<clipPath id="screen"><rect y="{top}" width="{w}" height="{rows * LINE}"/></clipPath>',
        f'<g clip-path="url(#screen)" font-family="{FAMILY}" font-size="{FONT}" fill="{theme["ink"]}"><g>',
    ]
    if len(lines) > rows:  # the window scrolls by a line when a line is shown below its last row
        offsets = ["0 0"] + [f"0 {-(n + 1 - rows) * LINE}" for n in range(rows, len(lines))]
        keys = ";".join(f"{t / total:.5f}" for t in [0.0] + shown[rows:])
        out.append(
            f'<animateTransform attributeName="transform" type="translate" values="{";".join(offsets)}" '
            f'keyTimes="{keys}" dur="{total:.2f}s" calcMode="discrete" repeatCount="indefinite"/>'
        )
    for n, line in enumerate(lines):
        y = BAR + PAD + FONT + n * LINE - (LINE - FONT)
        show = steps("opacity", ["0", "1"], [0.0, shown[n]], total)
        out.append(
            f'<text x="{PAD}" y="{y}" opacity="0" xml:space="preserve">'
            f'{body(line, line.startswith("$ "), theme)}{show}</text>'
        )
        if not line.startswith("$ "):
            continue
        # a prompt: its command is behind a cover that uncovers a character at each key, the cursor on its edge
        x = PAD + 2 * CHAR
        keys = len(line) - 2
        start = typed.get(n, shown[n])
        edges = [f"{x + k * CHAR:.2f}" for k in range(keys + 1)]
        times = [0.0] + [start + k * KEY for k in range(1, keys + 1)]
        if keys:
            out.append(
                f'<rect x="{x:.2f}" y="{y - FONT}" width="{w}" height="{LINE}" fill="{theme["background"]}">'
                f"{steps('x', edges, times, total)}</rect>"
            )
        leave = start + keys * KEY + ENTER  # the cursor leaves the line with the output; it stays on the last prompt
        blink = steps("opacity", ["0", "0.8", "0"], [0.0, shown[n], leave], total)
        if n == len(lines) - 1:
            blink = steps("opacity", ["0", "0.8"], [0.0, shown[n]], total)
        move = steps("x", edges, times, total) if keys else ""
        out.append(
            f'<rect x="{x:.2f}" y="{y - FONT + 1}" width="{CHAR}" height="{LINE - 3}" fill="{theme["ink"]}" '
            f'opacity="0">{move}{blink}</rect>'
        )
    out.append("</g></g></svg>")
    return "\n".join(out) + "\n"


def main() -> None:
    """Convert the captures named on the command line into one image."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--cast", metavar="IMAGE", default=None, help="an animated session into IMAGE")
    parser.add_argument("--theme", choices=sorted(THEMES), default="dark")
    parser.add_argument("--cols", type=int, default=None, help="width of the window, in characters")
    parser.add_argument("--rows", type=int, default=0, help="height of the window, in lines, at least")
    parser.add_argument("--title", default="", help="the title of the window")
    parser.add_argument("files", nargs="+", help="the captures, then the image (without --cast)")
    args = parser.parse_args()
    captures, image = (args.files, args.cast) if args.cast else (args.files[:-1], args.files[-1])
    texts = []
    for capture in captures:
        with open(capture, encoding="utf-8") as source:
            texts.append(source.read())
    if args.cast:
        svg = render_cast(texts, THEMES["dark"])
    else:
        svg = render(texts, THEMES[args.theme], args.cols, args.rows, args.title)
    with open(image, "w", encoding="utf-8") as target:
        target.write(svg)


if __name__ == "__main__":
    main()
