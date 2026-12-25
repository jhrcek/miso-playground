# miso playground

Standalone [miso](https://github.com/dmjio/miso) (Haskell frontend) apps, one per subdirectory, built with the
`miso` CLI, which compiles with **MicroHs, not GHC**. Notes verified with miso CLI 0.5.1 / MicroHs 0.18.3.0 /
miso 1.15 (December 2026); if `miso version` differs, trust `miso help`.

## Workflow

Commands (except `miso lsp`) read `miso.yml` in the current directory only, so `cd` into the app first. Set `NO_COLOR=1`.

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
- After `miso upgrade`, set the same version in `.github/workflows/deploy.yml`.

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
  `ms` / `fromMisoString` in the app, and put JSON instances in the app, on a newtype wrapper (`Store` below).
- The test module is named after its file (`module Spec`), not `Main`. A test fails by exiting non-zero.
- `Int` is presumably 32-bit in WebAssembly: use `Integer` for money and the like.
- `strip`, `intercalate`, `fromMisoStringEither` need an import from `Miso.String`; `Miso` does not export them.

## Example

A complete app for the `miso.yml` above: a list kept in local storage.

```haskell
-- src/Todo.hs
module Todo (Item (..), add) where

data Item = Item { itemId :: Int, title :: String } deriving (Show, Eq)

add :: String -> [Item] -> [Item]
add t is = is ++ [Item (1 + maximum (0 : map itemId is)) t]
```

```haskell
-- test/Spec.hs
module Spec (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import Todo

main :: IO ()
main = do
  let ok = map itemId (add "b" (add "a" [])) == [1, 2]
  putStrLn (if ok then "ok    ids" else "FAIL  ids")
  unless ok exitFailure
```

```haskell
-- app/Store.hs
{-# LANGUAGE OverloadedStrings #-}
module Store (load, save) where

import Miso.JSON
import Miso.Storage (getLocalStorage, setLocalStorage)
import Miso.String (MisoString, fromMisoString, ms)
import Todo

newtype Saved = Saved { unSaved :: [Item] }

instance ToJSON Saved where
  toJSON (Saved is) = object [ "items" .= [ object [ "id" .= itemId i, "title" .= ms (title i) ] | i <- is ] ]

instance FromJSON Saved where
  parseJSON = withObject "Saved" $ \o -> Saved <$> (mapM item =<< o .: "items")
    where item = withObject "Item" $ \o -> Item <$> o .: "id" <*> (fromMisoString <$> (o .: "title"))

save :: [Item] -> IO ()
save = setLocalStorage "todo" . encode . Saved

load :: IO (Maybe (Either MisoString [Item])) -- Nothing: not saved yet
load = fmap (fmap unSaved . eitherDecode) <$> getLocalStorage "todo"
```

```haskell
-- app/Main.hs
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Miso
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E      -- also onClick, onChange, onChecked, ...
import qualified Miso.Html.Property as P   -- also class_, checked_, selected_, ...
import Miso.Lens                           -- also %=, +=, this
import Miso.String (strip)
import qualified Store
import Todo

data Model = Model { _items :: [Item], _draft :: MisoString } deriving (Show, Eq) -- Eq is needed

items :: Lens Model [Item]
items = lens _items (\m x -> m { _items = x })

draft :: Lens Model MisoString
draft = lens _draft (\m x -> m { _draft = x })

data Action = Load | Loaded (Maybe (Either MisoString [Item])) | Type MisoString | Add

main :: IO ()
main = startApp defaultEvents app

app :: App Model Action
app = (component (Model [] "") update_ view_) { mount = Just Load }

-- Effect is a state monad over the model.  io runs IO and dispatches the
-- action it returns; io_ ignores the result.
update_ :: Action -> Effect context props Model Action
update_ = \case
  Load -> io (Loaded <$> Store.load)
  Loaded (Just (Right is)) -> items .= is
  Loaded (Just (Left e)) -> io_ (consoleError e)
  Loaded Nothing -> pure ()
  Type s -> draft .= s
  Add -> do
    new <- add . fromMisoString . strip <$> use draft <*> use items
    items .= new
    draft .= ""
    io_ (Store.save new)

view_ :: Model -> View context props Model Action
view_ m = H.main_ []
  [ H.form_ [ E.onSubmit Add ]             -- prevents the default itself
      [ H.input_ [ P.id_ "title", P.aria_ "label" "Title", P.value_ (_draft m), E.onInput Type ]
      , H.button_ [ P.type_ "submit" ] [ "Add" ]
      ]
  , H.ul_ [] [ H.li_ [ key_ (itemId i) ] [ text (ms (title i)) ] | i <- _items m ]
  ]
```

There are no Template Haskell lenses.
Routing: see `miso new x --template router`. Storage: `Miso.Storage`.

Look up anything else in the source of the exact miso version, not the web:
`~/.miso/src/bundled/mhs-*/miso-*/src/Miso/` (or unpack `~/.miso/mhs-*/miso-sources/miso-*.tar.gz`).
CLI manual: `gh api repos/haskell-miso/cli/contents/docs/manual.md -H 'Accept: application/vnd.github.raw'`.

## Checking in a browser

Type checks and native tests do not cover the UI. Serve it (`miso dev`, or `miso build` then
`miso serve --port N`) and drive it with `google-chrome --headless=new` over the DevTools protocol; Node has
`WebSocket` built in, so no packages are needed. Type with `Input.insertText` so that miso sees the events.

## Editor: the MicroHs language server

`miso lsp` (experimental) runs MicroHs's `mhs-lsp` with the source dirs and packages of the
nearest `miso.yml`. It checks with the same compiler as `miso`, so prefer it to HLS.

Once per machine, install the VS Code extension `microhs.mhs-lsp`. It is not on the marketplace: in a MicroHs checkout
of the CLI's version (tag `v0.18.3.0`), run `npm ci && npx vsce package --skip-license` in `src/LSP/vscode/`, then
`code --install-extension mhs-lsp-*.vsix`.

Once per app:

1. Copy `dyck-paths/.vscode/` to the app, and run `miso install` there (`miso lsp` installs nothing).
2. Open the app's directory in VS Code (not this one, or imports of miso are `Module not found`) and trust it.
3. Choose "Disable (Workspace)" on the "Haskell" extension, or HLS reports errors as well. No settings file can do this.

After `miso upgrade`, update the miso path in `mhs-lsp.librarySources`: go to definition into miso needs the package's
root (`~/.miso/src/bundled/mhs-*/miso-*`), not its `src/`. After a change to `miso.yml`, run "MicroHs: Restart Language
Server".

It checks on open and save (`"mhs-lsp.checkOnChange": true`: on every edit), and shows one error per file and no
warnings. Hover, completion and go to definition work for top-level names only. Open files with CPP, like `Miso.hs`,
show a false syntax error. The extension's "Run" link does not work for browser programs: use `miso dev`.

## Alternative: haskell-language-server

HLS gives warnings, local types and several errors at once, but from GHC. It works by compiling the app with GHC
(9.12.4 tested) next to the miso CLI, which ignores these files:

- `NAME.cabal`: mirrors `miso.yml` (library, executable, test-suite). List all modules, `containers` etc.
  explicitly; the test needs `ghc-options: -main-is Spec`.
- `cabal.project`: `packages: .`, `with-compiler: ghc-9.12.4`, `tests: True`, and a `source-repository-package`
  (`type: git`, `location: https://github.com/dmjio/miso`, `tag:` the commit in `miso.lock`).
- `hie.yaml`: `cradle:` containing `cabal:`.
- Add `dist-newstyle/` to `.gitignore`, and run `cabal build all` once. Open the app's directory as the editor root.

Do not use `miso cabal` for this: it covers only the library and omits `containers`. Go to definition from the app
into `src/` or miso returned nothing. GHC accepts more than MicroHs, so `miso watch` has the final word.
