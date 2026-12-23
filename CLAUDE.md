# miso playground

Standalone [miso](https://github.com/dmjio/miso) (Haskell frontend) apps, one per subdirectory, built with the
`miso` CLI, which compiles with **MicroHs, not GHC**. Notes verified with miso CLI 0.5.0 / MicroHs 0.18.3.0 /
miso 1.15 (December 2026); if `miso version` differs, trust `miso help`.

`tabsplit/` is the reference app (library + web + native tests, forms, localStorage, JSON). Copy its patterns
before researching the API.

## Workflow

Commands read `miso.yml` in the current directory only, so `cd` into the app first. Set `NO_COLOR=1`.

```sh
miso new NAME            # counter template; --template router|canvas|lynx|supabase
miso lock                # not done by `new`; commit miso.lock
timeout 6 miso watch     # quickest check: types of library, app and tests (~1.5s, then it waits for changes)
miso test                # build and run native tests (~2s)
miso build               # release: public/, static files (~5s)
miso dev --port 8055     # serve + rebuild + reload; runs until killed, so run in background
miso lint                # hlint
miso add PKG             # Hackage dependency (untested here)
miso doctor              # when the toolchain misbehaves
```

- Only the first type error is reported: fix, rerun, repeat.
- `dev` and `build` both write `public/`: run `build` last. A failed `dev` build keeps the last good page.
- The `emcc: unexpected binaryen version` warning is harmless here.

## Project layout

For anything beyond a toy, replace the template's top-level `main`/`source-dirs`/`target` (they can't be combined
with `executables:`):

```yaml
name: myapp
version: 0.1.0
library:                 # pure logic, no miso
  source-dirs: [src]
executables:
  web:
    main: Main
    source-dirs: [app]
    target: browser      # omitted = native
    dependencies: [miso]
tests:
  spec:
    main: Spec
    source-dirs: [test]
```

`static/` is copied to `public/`; put CSS there and link it from `static/index.html`.
`containers`, `mtl` and `transformers` come with the tool.

## Gotchas

- **Keep `MisoString` (and `Miso.JSON`) out of `src/` and `test/`.** It is a JavaScript string: native programs
  using it compile, then die with `ERR: FFI unknown ..._JSString`. Use `String` in the library, convert with
  `ms` / `fromMisoString` in the app, and put JSON instances in the app (newtype wrapper: `tabsplit/app/Store.hs`).
- The test module is named after its file (`module Spec`), not `Main`. A test fails by exiting non-zero.
- `Int` is presumably 32-bit in WebAssembly: use `Integer` for money and the like.
- `strip`, `intercalate`, `fromMisoStringEither` need an import from `Miso.String`; `Miso` does not export them.

## miso API in brief

```haskell
import Miso
import qualified Miso.Html.Element as H    -- H.div_ [attrs] [children]
import qualified Miso.Html.Event as E      -- onClick, onInput, onChange, onChecked, onSubmit (prevents default)
import qualified Miso.Html.Property as P   -- class_, value_, checked_, aria_ "label" "..."
import Miso.Lens                           -- lens, use, .=, %=, +=, this

main = startApp defaultEvents app

app :: App Model Action                    -- Model needs Eq
app = (component initialModel update_ view_) { mount = Just Load }

update_ :: Action -> Effect context props Model Action   -- a state monad over Model
-- io act: run IO, dispatch the Action it returns;  io_ act: run IO, ignore the result

view_ :: Model -> View context props Model Action        -- text (ms x); key_ on list items
```

No Template Haskell lenses: write `field = lens _field (\m x -> m { _field = x })`.
Routing: see `miso new x --template router`. Storage: `Miso.Storage`.

Look up anything else in the source of the exact miso version, not the web:
`~/.miso/src/bundled/mhs-*/miso-*/src/Miso/` (or unpack `~/.miso/mhs-*/miso-sources/miso-*.tar.gz`).
CLI manual: `gh api repos/haskell-miso/cli/contents/docs/manual.md -H 'Accept: application/vnd.github.raw'`.

## Checking in a browser

Type checks and native tests do not cover the UI. Serve it (`miso dev`, or `miso build` then
`miso serve --port N`) and drive it with `google-chrome --headless=new` over the DevTools protocol; Node has
`WebSocket` built in, so no packages are needed. Type with `Input.insertText` so that miso sees the events.

## haskell-language-server

HLS works by compiling the app with GHC (9.12.4 tested) next to the miso CLI, which ignores these files:

- `NAME.cabal`: mirrors `miso.yml` (library, executable, test-suite). List all modules, `containers` etc.
  explicitly; the test needs `ghc-options: -main-is Spec`.
- `cabal.project`: `packages: .`, `with-compiler: ghc-9.12.4`, `tests: True`, and a `source-repository-package`
  (`type: git`, `location: https://github.com/dmjio/miso`, `tag:` the commit in `miso.lock`).
- `hie.yaml`: `cradle:` containing `cabal:`.
- Add `dist-newstyle/` to `.gitignore`, and run `cabal build all` once. Open the app's directory as the editor root.

Do not use `miso cabal` for this: it covers only the library and omits `containers`. Go to definition from the app
into `src/` or miso returned nothing. GHC accepts more than MicroHs, so `miso watch` has the final word.
