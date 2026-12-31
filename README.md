# fortfont

Fonts in Fortran: TrueType outlines and embedded bitmaps rendered at a pixel
size, and the installed fonts found without fontconfig. It builds with
gfortran and LFortran.

```fortran
use fortfont
use fortfont_find, only: font_find
type(font_t) :: font
type(glyph_t) :: g
character(len=:), allocatable :: path
integer :: face
call font_find("Selawik", "Semibold", 0, path, face)
if (font_open_file(font, path, 15, face)) then
    if (font_glyph(font, iachar("A"), g)) print *, g%width, g%height, g%advance
end if
```

- Outlines (`glyf`, simple and composite) filled with exact area coverage,
  scaled in FreeType's 26.6 fixed point so that metrics, advances and glyph
  boxes equal FreeType's. Overlapping contours are filled at four times the
  size and averaged, as FreeType does.
- Hinting (`font_set_hinting`): the font's TrueType instructions run as in
  FreeType's default interpreter (version 40, grey-scale), so hinted glyphs
  equal FreeType's and the desktop's. Fonts that FreeType auto-hints (no
  `fpgm`, at most 7 bytes of `prep`) stay unhinted. CFF outlines, such as Noto
  Sans CJK, are fitted vertically by their stems and alignment zones.
- One glyph for a sequence of characters (`font_sequence_glyph`): flags, skin
  tones, joined emoji and keycaps, by the ligatures of the font's `GSUB` table.
- Sizes in 64ths of a pixel (`font_set_char_size`), as FT_Set_Char_Size.
- Bold and italic made from a regular font (`font_set_style`) where a family has
  no such face: emboldened as FreeType does and slanted as cairo does.
- Embedded bitmaps: monochrome and grey strikes (EBLC/EBDT, as in `.otb`
  bitmap fonts) and colour glyphs (CBLC/CBDT, PNG through
  [fortimg](https://github.com/lazy-fortran/fortimg)).
- Collections (`.ttc`), kerning (`kern` table), names and weights.
- Math fonts (`MATH` table, module `fortfont_math` for the constant names):
  the constants that place fractions, scripts, radicals and limits, and per
  glyph the italic correction, accent attachment, cut-in kerns, size variants
  and the parts that build a delimiter or arrow of any size. Glyphs by index
  (`font_glyph_index`, `font_glyph_at`, `font_glyph_extents`) reach the
  unencoded variants and parts.
- `font_find`: the font folders of the user and the system (or the folders in
  `FORTFONT_PATH`, separated by `:`) are scanned once,
  reading only the headers of each file; families match case-insensitively,
  styles by weight and slant, bitmap fonts by strike size. The index is cached
  in `$XDG_CACHE_HOME/fortfont-index.txt` and refreshed for new or changed files.

The outline rasteriser is a Fortran port of
[stb_truetype](https://github.com/nothings/stb) by Sean Barrett (public domain
or MIT), first written for fortplot.

## Tests

```sh
fo test        # or: fpm test
```

The tests build their fonts in memory (outline, bitmap and colour fonts) and
compare fortfont with FreeType (`libfreetype.so.6`, opened at run time, test
only): metrics, advances, kerning and glyph boxes equal, bitmap and colour
glyphs equal, outline coverage within 24 of 255. The system's DejaVu Sans and
DejaVu Sans Mono are compared as well, unhinted and hinted, and where installed
chicago95's bitmap fonts and hinted More Perfect DOS VGA, Liberation Sans and
Mono, Times New Roman, Roboto, TeX Gyre Termes and Noto Sans and Serif CJK. The `MATH` tables of Latin Modern Math,
Noto Sans Math and DejaVu Math TeX Gyre, where installed, equal HarfBuzz's
(`libharfbuzz.so.0`, opened at run time, test only) for every constant and
glyph, and so do the glyphs' ink boxes and Noto Color Emoji's glyphs for sequences. Font discovery runs on a font folder the
test writes.
