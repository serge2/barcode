#!/usr/bin/env python3
"""Regenerate priv/ocrb_font.png, the OCR-B masters the decorators draw the
human readable text with.

The glyphs are rendered from the OCR-B font into fixed CELL_W x CELL_H
grayscale cells and laid side by side in one strip image; the library reads
that PNG when it loads (see src/ocrb_font.erl).  Run this whenever a glyph
changes or new ones are added.

The order of the cells is the order the library indexes them by, and
src/ocrb_font.erl repeats it: the ten digits first, where they have always
been, then the printable characters of Latin-1 in the order of their
codepoints.  A cell keeps the ink of its glyph on a common baseline, so a
line of mixed letters and digits stands straight; the library reads the ink
rows back out of the strip and crops a line of text to the band its glyphs
actually cover.

The font is "OCR-B" by Raisty, licensed under the SIL Open Font License 1.1
(see LICENSE-OCR-B in the repository root).  The official font files come with
the repository as a zip, and the script reads the TrueType face out of it, so
a plain run regenerates the masters of this repository:

    python3 scripts/ocrb_font.py

The defaults are font font/OCR-B.zip and output priv/ocrb_font.png.  Either
may be named on the command line, and a font may be a .zip, a .ttf or an
.otf:

    python3 scripts/ocrb_font.py [font.zip|font.ttf] [output.png]

An inverted preview is written to tmp/ for a quick visual check.  The library
does not need the script to run: priv/ocrb_font.png is part of the repository,
and the script is there for whoever wants to see how the masters were made or
to change a glyph.
"""
import io
import os
import sys
import zipfile
from PIL import Image, ImageFont, ImageDraw

CELL_W = 57          # monospace cell width, the glyph advance
BASELINE = 82        # the row the ink of a digit stands on, inside the cell
CELL_H = 106         # BASELINE + 24: the tallest accent reaching 15 rows
                     # above a digit, the deepest descender 22 rows below it,
                     # with a row of margin at each hand
CANVAS_BASELINE = 100    # the baseline row of the throwaway canvas
SIZE = 66            # font size that makes the digits about 64 px tall

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def glyphs():
    """The characters of the strip, in the order the library indexes them.

    The ten digits, then the printable characters of Latin-1 by codepoint,
    0x20 to 0x7E and 0xA0 to 0xFF.  The soft hyphen 0xAD is left out, it has
    no ink of its own; the two spaces are kept as empty cells, so that a
    space between words costs its advance and nothing else.
    """
    return ([chr(d) for d in range(ord("0"), ord("9") + 1)]
            + [chr(c) for c in range(0x20, 0x7F)]
            + [chr(c) for c in range(0xA0, 0x100) if c != 0xAD])


def load_font(path):
    """The face to render: a .ttf, an .otf, or the TrueType face of a zip.

    The repository ships the official font as a zip, so the zip is opened in
    memory and its .ttf is handed to the renderer; nothing is unpacked to disk.
    """
    if path.lower().endswith(".zip"):
        with zipfile.ZipFile(path) as archive:
            name = next(n for n in archive.namelist()
                        if n.lower().endswith(".ttf"))
            return ImageFont.truetype(io.BytesIO(archive.read(name)), SIZE)
    return ImageFont.truetype(path, SIZE)


def render(font_path):
    """One CELL_W x CELL_H cell per glyph, its baseline on row BASELINE."""
    font = load_font(font_path)
    cells = []
    for ch in glyphs():
        if ch.strip() == "":
            cells.append(Image.new("L", (CELL_W, CELL_H), 0))
            continue
        # Render the glyph on a generous canvas with its baseline on the row
        # BASELINE_OF_CANVAS, then crop to its ink.
        canvas = Image.new("L", (200, 200), 0)
        ImageDraw.Draw(canvas).text((100, CANVAS_BASELINE), ch, font=font,
                                    fill=255, anchor="ls")
        box = canvas.getbbox()
        ink = canvas.crop(box)
        # The cell is placed by the baseline, not by the ink: a digit or a
        # capital stands on it, a descender hangs below it, and a line of mixed
        # characters keeps its line.
        cell = Image.new("L", (CELL_W, CELL_H), 0)
        cell.paste(ink, ((CELL_W - ink.width) // 2,
                         BASELINE + box[1] - CANVAS_BASELINE))
        cells.append(cell)
    return cells


def strip(cells):
    """Lay the cells side by side: row y holds cell 0 row y ++ cell 1 row y ++ ..."""
    w = CELL_W * len(cells)
    data = bytearray(w * CELL_H)
    for d, cell in enumerate(cells):
        raw = cell.tobytes()
        for y in range(CELL_H):
            data[y * w + d * CELL_W : y * w + (d + 1) * CELL_W] = \
                raw[y * CELL_W : (y + 1) * CELL_W]
    return Image.frombytes("L", (w, CELL_H), bytes(data))


def main(argv):
    font_path = argv[1] if len(argv) > 1 \
        else os.path.join(REPO, "font/OCR-B.zip")
    out_path = argv[2] if len(argv) > 2 \
        else os.path.join(REPO, "priv/ocrb_font.png")

    cells = render(font_path)
    img = strip(cells)
    img.save(out_path)
    print("saved", out_path, img.size, img.mode, len(cells), "cells")

    # Inverted preview for a quick visual check.
    os.makedirs(os.path.join(REPO, "tmp"), exist_ok=True)
    preview = os.path.join(REPO, "tmp/ocrb_font_preview.png")
    img.point(lambda p: 255 - p).save(preview)
    print("preview", preview)


if __name__ == "__main__":
    main(sys.argv)
