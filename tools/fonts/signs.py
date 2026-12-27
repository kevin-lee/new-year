"""Makes `static/styles/font-signs.css`: the few characters of the signs in the drawing, inside the style sheet.

The whole font files have 250 kB for about 40 characters, and the picture has to wait for them. Run this again after a change of a
sign, from the root of the repository:

    uv run --with 'fonttools[woff]' tools/fonts/signs.py
"""
import base64
import io
import pathlib

from fontTools.merge import Merger
from fontTools.subset import Options, Subsetter
from fontTools.ttLib import TTFont

FILES = pathlib.Path("node_modules/@fontsource")
# The family in the drawing, the weight, the package, the name of its files, and the characters.
SIGNS = [
    ("Sign Hand", 700, "gaegu", "gaegu-*-700-normal*.woff2", "서울 보신각 제야의 종 새해 복 많이 받으세요."),
    ("Sign Number", 800, "bodoni-moda", "bodoni-moda-latin-800-normal.woff2", "0123456789"),
    ("Sign Serif", 700, "noto-serif-kr", "noto-serif-kr-*-700-normal*.woff2", "閣信普XVI"),
]


def subset(path, characters):
    font = TTFont(path)
    options = Options()
    options.hinting = False
    options.layout_features = []
    subsetter = Subsetter(options)
    subsetter.populate(unicodes=characters)
    subsetter.subset(font)
    font.flavor = None
    out = io.BytesIO()
    font.save(out)
    out.seek(0)
    return out


def face(family, weight, package, pattern, text):
    missing, parts = {ord(c) for c in text if c != " "}, []
    for path in sorted((FILES / package / "files").glob(pattern)):
        found = missing & set(TTFont(path).getBestCmap())
        if found:
            parts.append(subset(path, found))
            missing -= found
    if missing:
        raise SystemExit(f"{package} has no {[chr(c) for c in missing]}")
    font = Merger().merge(parts) if len(parts) > 1 else TTFont(parts[0])
    font.flavor = "woff2"
    out = io.BytesIO()
    font.save(out)
    data = base64.b64encode(out.getvalue()).decode()
    print(f"{family}: {len(text)} characters, {len(out.getvalue())} bytes")
    ranges = ", ".join(f"U+{c:04X}" for c in sorted({ord(c) for c in text if c != " "}))
    return (
        f'@font-face {{\n  font-family: "{family}";\n  font-style: normal;\n  font-weight: {weight};\n'
        f'  src: url("data:font/woff2;base64,{data}") format("woff2");\n  unicode-range: {ranges};\n}}\n'
    )


note = "/* The characters of the signs in the drawing. `tools/fonts/signs.py` makes this file, so do not edit it. */\n\n"
pathlib.Path("static/styles/font-signs.css").write_text(note + "\n".join(face(*sign) for sign in SIGNS))
