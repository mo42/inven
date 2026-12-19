Third-party browser libraries, committed as-is (no npm / build step).

| File | Library | Version | License | Source |
|---|---|---|---|---|
| `d3.min.js` | d3 | 7.9.0 | ISC (`d3-LICENSE`) | https://cdn.jsdelivr.net/npm/d3@7.9.0/dist/d3.min.js |
| `parallel-plots.js`, `parallel-plots.css` | parallel-plots | 0.1.0 (3932e35) | MIT | https://github.com/mo42/parallel-plots (same author as inven) |
| `cropper.min.js` | Cropper.js | 1.6.2 | MIT (`cropper-LICENSE`) | https://cdn.jsdelivr.net/npm/cropperjs@1.6.2/dist/cropper.min.js |
| `cropper.min.css` | Cropper.js | 1.6.2 | MIT (`cropper-LICENSE`) | https://cdn.jsdelivr.net/npm/cropperjs@1.6.2/dist/cropper.min.css |
| `icons/*.svg` | Material Symbols (outlined, weight 400) | 0.49.0 | Apache-2.0 (`icons/LICENSE`) | https://cdn.jsdelivr.net/npm/@material-symbols/svg-400@0.49.0/outlined/ |

They are embedded into the `inven` binary at build time (see `src/Assets.hs`),
like `style.css` and `script.js`. The icons are put into each page as an SVG
sprite; to add one, download `<name>.svg` from the source above into `icons/`
and use `icon "<name>"` in `src/Web.hs`.
