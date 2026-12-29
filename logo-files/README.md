# mantralite hex sticker

The curves and amber point echo the closing sequence of MANTRA’s Tide
trailer. The lettering follows the app’s MANTRA and italic lite wordmark.

- `mantralite-hex-master.png` is a transparent 1200 × 1390 PNG at 72 dpi.
  The 1160 × 1340 artwork starts at (20, 25).
- `logo.png` and `../man/figures/logo.png` are identical 240 × 278 PNGs.
  The package README displays the latter at 139 pixels high.
- `../pkgdown/favicon/` holds the square icons, embedded PNG in an SVG
  wrapper, multi-size ICO and site manifest.

Run `bash logo-files/build-assets.sh` from the repository root to export
the small images from the master with ImageMagick 7. Add `--draw` to
recreate the master from `draw.R` with R, ragg, systemfonts and the macOS
Baskerville SemiBold and SemiBold Italic fonts.
