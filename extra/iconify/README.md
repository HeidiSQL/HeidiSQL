# Iconify icon pack

`generate.py` builds the `ImageListIconify` component in `source/main.lfm`: 210 icons with the
same image indexes as `ImageListMain` (Icons8) and `ImageListSilk`, in 16, 24, 32 and 48 px.
The preferences dialog lists it automatically as icon pack "Iconify" (any `TImageList` on the
main form with `Tag <> 0`).

Run from the lazarus checkout root, then do a full build (the .lfm is only re-embedded when
main.pas is recompiled):

    py -3.12 -I extra/iconify/generate.py [--magick <path to magick.exe>]

Requirements: Python 3 with Pillow, ImageMagick 7 with rsvg delegate, internet access to
`api.iconify.design`.

## mapping.txt

One line per image index: `index|icon|color|size|note`

- `icon`: Iconify name, without prefix = `withicons-suite`. `base+badge` composes two icons,
  badge at the bottom right. `keep` takes over the current bitmap from `ImageListMain`, for
  logos which are not available on Iconify (TokuDB, InfiniDB, Infobright, ProxySQL).
- `color`: `-` keeps original colors. A color name (green, red, yellow, orange, violet, cyan,
  gray) swaps the blue palette of withicons-suite. `#RRGGBB` fills monochrome icons
  (simple-icons) which use `currentColor`.
- `size`: `s` renders the icon at 60 % centered, like the Icons8 "-small" variants.

The meaning of each index: see `TConnectionParameters.GetImageIndex`, the `ICONINDEX_*`
constants in `const.inc`, and the `ImageIndex` references in the .lfm files. Names of the
original Icons8 images are in `VirtualImageListMain` in main.dfm of the Delphi branch.

When adding an icon to `ImageListMain`, also add a line here and regenerate, otherwise the
Iconify pack has fewer icons than the others. Adjust `ICON_COUNT` in `generate.py`.
