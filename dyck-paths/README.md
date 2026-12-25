# dyck-paths

An interactive, visual explainer of Dyck paths, built with [miso](https://haskell-miso.org). One path is shared by the
whole page: reshape it, measure it, count its siblings, split it at its first return, derive the Catalan formula by
reflection, and see it as parentheses, trees and a triangulated polygon.

- `src/Dyck.hs`: the combinatorics, without miso; tested in `test/Spec.hs`
- `app/Draw.hs`: SVG drawings
- `app/Main.hs`: model, update and page text
- `static/`: page and styles

```sh
miso dev --port 8055   # serve, rebuild and reload
miso test              # native tests of the combinatorics
miso build             # release, in public/
```
