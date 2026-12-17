# fortfont delivery plan

Outlines, hinting, bitmap strikes, kerning from `kern` and font discovery are
done (see [README.md](README.md)). The next goals come from office documents,
which name fonts the system may lack and use OpenType layout tables.

## F1: office fonts

- [x] Metric-compatible substitution in `font_find`: Carlito for Calibri,
      Caladea for Cambria, Liberation Sans, Serif and Mono for Arial, Times New
      Roman and Courier New, and a reported fallback for any other family.
      Caladea's advances differ from Cambria's by about 4 %; Carlito's equal
      Calibri's.
- [ ] Discovery on macOS in `/System/Library/Fonts`, `/Library/Fonts` and
      `~/Library/Fonts`, including `.ttc` collections.
- [x] CFF outlines (`.otf`, CID-keyed `.ttc`), compared with FreeType.

Acceptance: advances of Carlito and Calibri agree for every Latin-1 glyph where
both are installed, discovery finds the system fonts on faepmac1, and CFF
glyphs agree with FreeType within the outline tolerance.

## F2: OpenType layout

- [ ] GPOS pair kerning and mark positioning, GSUB ligatures and single
      substitutions, for Latin, Greek and Cyrillic.
- [ ] Shaping of complex scripts and bidirectional text (UAX #9), so that tx
      can drop HarfBuzz.

Acceptance: glyph ids and positions equal HarfBuzz's (opened at run time,
test only) for generated strings in the installed fonts.
