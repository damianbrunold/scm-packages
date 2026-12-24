# font-inter

Inter as a library, for programs that draw or embed text without a font file:
`(scm fonts inter)` has `inter-regular` and `inter-black`, fonts for dabscm's `(scm truetype)`.

```sh
scm install font-inter      # needs dabscm 3.0.0
```

```scheme
(import (scheme base) (scm truetype) (scm fonts inter))

(font-text-width inter-regular 16 "Teashop")   ; the width at 16 pixels per em
(font->truetype inter-black "Inter")   ; a font file, to embed in a PDF
```

They cover Latin, Greek and Cyrillic; other characters are drawn as "?".

## Source and licence

- **Source:** Inter 4.1, Regular and Black, <https://github.com/rsms/inter>
- **Author:** The Inter Project Authors
- **License:** SIL Open Font License 1.1 (no Reserved Font Name)

The glyph outlines, advances and GPOS kerning of the same characters as
the DejaVu subset, with the OpenType features `ss07 ss08 cv03 cv04 cv10
tnum` applied, extracted by `notes/gen-font.scm inter`. These are the
features the canton of Zurich's web design system prescribes for Inter,
plus tabular figures. The licence is reproduced in full at the top of the
file; as Inter declares no Reserved Font Name, the subset keeps the name.
