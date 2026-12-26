#!/usr/bin/env python3
"""Regenerate priv/ocrb_font.png, the OCR-B digit masters the decorators draw
the human readable text with.

The ten digits are rendered from the OCR-B font into fixed CELL_W x CELL_H
grayscale cells and laid side by side in one strip image; the library reads
that PNG when it loads (see src/ocrb_font.erl).  Run this whenever the digits
change or new glyphs are added, say the letters Code128 will one day need.

The font is "OCR-B" by Raisty, licensed under the SIL Open Font License 1.1
(see LICENSE-OCR-B in the repository root).  The font file itself is not part
of this repository, so point the script at your own copy:

    python3 scripts/ocrb_font.py [font.ttf] [output.png]

The defaults are font tmp/ocrb/font/OCR-B.ttf and output priv/ocrb_font.png.
An inverted, magnified preview is written to tmp/ for a quick visual check.
"""
import os
import sys
from PIL import Image, ImageFont, ImageDraw

CELL_W = 57          # monospace cell width, the digit advance
CELL_H = 64          # cell height
SIZE = 66            # font size that makes the digits about 63-64 px tall

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def render(font_path):
    """The digits 0-9, each centred in its own CELL_W x CELL_H grayscale cell."""
    font = ImageFont.truetype(font_path, SIZE)
    cells = []
    for d in range(10):
        # Render the digit on a generous canvas, then crop to its ink.
        canvas = Image.new("L", (200, 200), 0)
        ImageDraw.Draw(canvas).text((100, 100), str(d), font=font, fill=255,
                                    anchor="mm")
        ink = canvas.crop(canvas.getbbox())
        # Centre the ink in the fixed cell.
        cell = Image.new("L", (CELL_W, CELL_H), 0)
        cell.paste(ink, ((CELL_W - ink.width) // 2, (CELL_H - ink.height) // 2))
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
        else os.path.join(REPO, "tmp/ocrb/font/OCR-B.ttf")
    out_path = argv[2] if len(argv) > 2 \
        else os.path.join(REPO, "priv/ocrb_font.png")

    img = strip(render(font_path))
    img.save(out_path)
    print("saved", out_path, img.size, img.mode)

    # Inverted, magnified preview for a quick visual check.
    os.makedirs(os.path.join(REPO, "tmp"), exist_ok=True)
    preview = os.path.join(REPO, "tmp/ocrb_font_preview.png")
    img.point(lambda p: 255 - p).resize((img.width * 4, img.height * 4),
                                        Image.NEAREST).save(preview)
    print("preview", preview)


if __name__ == "__main__":
    main(sys.argv)