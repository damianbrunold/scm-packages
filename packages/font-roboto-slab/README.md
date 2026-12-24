# font-roboto-slab

Roboto Slab as a library, for programs that draw or embed text without a font file:
`(scm fonts roboto-slab)` has `roboto-slab-regular` and `roboto-slab-bold`, fonts for dabscm's `(scm truetype)`.

```sh
scm install font-roboto-slab      # needs dabscm 3.0.0
```

```scheme
(import (scheme base) (scm truetype) (scm fonts roboto-slab))

(font-text-width roboto-slab-regular 16 "Teashop")   ; the width at 16 pixels per em
(font->truetype roboto-slab-bold "Roboto Slab")   ; a font file, to embed in a PDF
```

They cover Latin, Greek and Cyrillic; other characters are drawn as "?".

## Source and licence

- **Source:** Roboto Slab 2.002, Regular and Bold, <https://github.com/googlefonts/robotoslab>
- **Author:** The Roboto Slab Project Authors (Christian Robertson)
- **License:** Apache License 2.0; Roboto Slab is a trademark of Google

The glyph outlines, advances and GPOS kerning of those of the DejaVu
subset's characters the fonts have (Roboto Slab has no arrows and only
some superscript digits), extracted by `notes/gen-font.scm roboto-slab`.
The licence is reproduced in full at the top of the file.
