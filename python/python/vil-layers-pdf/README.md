# vil-layers-pdf

Renders layers 0-2 of a Vial keyboard layout (`.vil`) for a 34-key split board as a printable A4 PDF.

```sh
nix run . -- ~/Downloads/layout.vil ~/Downloads/layout-layers.pdf
```

Layer titles are hardcoded in `LAYER_TITLES` in `render_layers.py`; update them when the layout changes.
