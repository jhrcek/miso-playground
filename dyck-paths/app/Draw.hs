{-# LANGUAGE OverloadedStrings #-}
-- | SVG drawings of paths and of the objects they correspond to.
module Draw
  ( Geo (..), bigGeo, bigW, bigH, thumb, miniPath
  , lattice, ground, trail, cells, area, dots, label, frame
  , levelLinks, arcs, planeView, binView, triangulation, walkView, oddsView
  ) where

import Dyck
import Miso hiding ((!!))
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P
import qualified Miso.Svg.Element as S
import qualified Miso.Svg.Property as SP

-- | Pixels per step, and the pixel position of the start of the path.
data Geo = Geo { unit :: Int, ox :: Int, oy :: Int }

px, py :: Geo -> Int -> Int
px g x = ox g + unit g * x
py g y = oy g - unit g * y

n_ :: Int -> MisoString
n_ = ms

bigW, bigH :: Int
bigW = 880
bigH = 470

-- | The path centred on a drawing of constant size.
bigGeo :: Int -> Geo
bigGeo n = Geo u (bigW `div` 2 - u * n) 430
  where u = min 80 (800 `div` (2 * n))

frame :: Int -> Int -> MisoString -> MisoString -> [View c p m a] -> View c p m a
frame w h cls name = S.svg_
  [ SP.viewBox_ ("0 0 " <> n_ w <> " " <> n_ h), P.class_ cls
  , P.role_ "img", P.aria_ "label" name ]

seg :: MisoString -> (Int, Int) -> (Int, Int) -> View c p m a
seg cls (x1, y1) (x2, y2) = S.path_
  [ P.class_ cls, SP.d_ ("M " <> n_ x1 <> " " <> n_ y1 <> " L " <> n_ x2 <> " " <> n_ y2) ]

circle :: MisoString -> Int -> (Int, Int) -> View c p m a
circle cls r (x, y) = S.circle_ [ P.class_ cls, SP.cx_ (n_ x), SP.cy_ (n_ y), SP.r_ (n_ r) ]

label :: MisoString -> (Int, Int) -> MisoString -> View c p m a
label cls (x, y) s = S.text_ [ P.class_ cls, SP.x_ (n_ x), SP.y_ (n_ y) ] [ text s ]

points :: [(Int, Int)] -> MisoString
points ps = mconcat [ n_ x <> "," <> n_ y <> " " | (x, y) <- ps ]

group :: [View c p m a] -> View c p m a
group = S.g_ []

-- | Every point some Dyck path of this size visits.
lattice :: Geo -> Int -> View c p m a
lattice g n = group
  [ circle "lattice" 3 (px g x, py g y) | x <- [0 .. 2 * n], y <- [0 .. min x (2 * n - x)], even (x + y) ]

ground :: Geo -> Int -> View c p m a
ground g n = seg "ground" (px g 0 - 24, py g 0) (px g (2 * n) + 24, py g 0)

-- | The steps of a path starting at the given point.
trail :: Geo -> (Int, Int) -> Path -> View c p m a
trail g (x0, y0) p = group
  [ seg (if s == U then "step up" else "step down") (at x h) (at (x + 1) (if s == U then h + 1 else h - 1))
  | (x, h, s) <- zip3 [x0 ..] (map (+ y0) (heights p)) p ]
  where at x h = (px g x, py g h)

dots :: Geo -> MisoString -> Int -> [(Int, Int)] -> View c p m a
dots g cls r ps = group [ circle cls r (px g x, py g y) | (x, y) <- ps ]

-- | Unit diamonds around the given centres.
cells :: Geo -> [(Int, Int)] -> View c p m a
cells g cs = group
  [ S.polygon_ [ P.class_ "cell", SP.points_ (points
      [ (px g (x - 1), py g y), (px g x, py g (y + 1)), (px g (x + 1), py g y), (px g x, py g (y - 1)) ]) ]
  | (x, y) <- cs ]

-- | The region between a path starting at the given point and its base level.
area :: MisoString -> Geo -> Int -> Int -> Path -> View c p m a
area cls g x0 y0 p = S.polygon_
  [ P.class_ cls, SP.points_ (points [ (px g x, py g (y0 + h)) | (x, h) <- zip [x0 ..] (heights p) ]) ]

-- | A one-colour miniature.
thumb :: Path -> View c p m a
thumb p = S.svg_ [ SP.viewBox_ ("0 0 " <> n_ (20 * n + 8) <> " " <> n_ (10 * n + 8)), P.class_ "thumb", P.aria_ "hidden" "true" ]
  [ seg "thumb-ground" (4, py g 0) (px g (2 * n), py g 0)
  , S.polyline_ [ P.class_ "thumb-line", SP.points_ (points [ (px g x, py g h) | (x, h) <- zip [0 ..] (heights p) ]) ] ]
  where
    n = semilength p
    g = Geo 10 4 (10 * n + 4)

miniPath :: Path -> View c p m a
miniPath p = S.svg_ [ SP.viewBox_ "0 0 176 94", P.class_ "mini", P.aria_ "hidden" "true" ] [ ground g n, trail g (0, 0) p ]
  where
    n = semilength p
    u = min 20 (160 `div` (2 * n))
    g = Geo u (88 - u * n) 86

-- Bijections.  Each takes the selected pair and what to do on selecting one.

pick :: (Int -> a) -> Int -> Int -> MisoString -> [View c p m a] -> View c p m a
pick act sel k cls = S.g_
  [ P.classList_ [("pick", True), (cls, True), ("sel", k == sel)], E.onMouseOver (act k), E.onClick (act k) ]

small :: Path -> Geo
small p = Geo u (180 - u * n) 190
  where
    n = semilength p
    u = min 40 (330 `div` (2 * n))

-- | The path, with a horizontal line from each up step to its partner.
levelLinks :: (Int -> a) -> Int -> Path -> View c p m a
levelLinks act sel p = frame 360 210 "obj" "The path with each up step joined to its matching down step"
  (ground g (semilength p) : layer band ++ layer steps)
  where
    g = small p
    hs = heights p
    half = unit g `div` 2
    -- The bands lie below all steps.  The order must not depend on the selection:
    -- miso would move the steps from pair to pair, and the style sheet animates that.
    layer draw = [ pick act sel k "" (draw k i j) | (k, (i, j)) <- zip [0 ..] (matching p) ]
    band _ i j =
      [ S.rect_ [ P.class_ "hit", SP.x_ (n_ (px g i)), SP.y_ (n_ (py g (hs !! i + 1))), P.width_ (n_ (px g (j + 1) - px g i)), P.height_ (n_ (unit g)) ] ]
    steps k i j =
      let h = hs !! i
          y = py g h - half
      in [ seg "link" (px g i + half, y) (px g j + half, y)
         , seg "step up" (px g i, py g h) (px g (i + 1), py g (h + 1))
         , seg "step down" (px g j, py g (h + 1)) (px g (j + 1), py g h)
         , label "num" (px g i + half - 9, y - 8) (n_ (k + 1)) ]

-- | Balanced parentheses, matching ones joined by arcs.
arcs :: (Int -> a) -> Int -> Path -> View c p m a
arcs act sel p = frame 360 210 "obj" "Balanced parentheses joined by arcs"
  [ pick act sel k "" (pair i j) | (k, (i, j)) <- zip [0 ..] (matching p) ]
  where
    w = min 30 (330 `div` length p)
    at i = 180 - w * length p `div` 2 + w * i + w `div` 2
    base = 160
    pair i j =
      let r = (at j - at i) `div` 2
          ry = min r (18 + r * 3 `div` 5)
          curve = "M " <> n_ (at i) <> " " <> n_ (base - 24) <> " A " <> n_ r <> " " <> n_ ry <> " 0 0 1 " <> n_ (at j) <> " " <> n_ (base - 24)
      in [ S.path_ [ P.class_ "hit-line", SP.d_ curve ]
         , S.path_ [ P.class_ "arc", SP.d_ curve ]
         , label "paren up-text" (at i, base) "("
         , label "paren down-text" (at j, base) ")" ]

node :: (Int -> a) -> Int -> Int -> (Int, Int) -> View c p m a
node act sel k (x, y) = pick act sel k "node" [ circle "disc" 13 (x, y), label "num" (x, y + 5) (n_ (k + 1)) ]

-- | Spread columns over the width of a drawing.
column :: Int -> Int -> Int
column total i = 180 + (2 * i - (total - 1)) * w `div` 2
  where w = min 44 (320 `div` max 1 total)

-- | The ordered tree: the path is a walk around it.
planeView :: (Int -> a) -> Int -> Path -> View c p m a
planeView act sel p = frame 360 210 "obj" "Ordered tree" (edges ++ circle "root" 7 rootAt : nodes)
  where
    forest = planeTree p
    leaves = sum (map count forest)
    gap = min 48 (165 `div` height p)
    rootAt = (mid 0 leaves, 22)
    mid a w = 180 + (2 * a + w - leaves) * min 48 (320 `div` leaves) `div` 2
    count (Plane _ []) = 1 :: Int
    count (Plane _ cs) = sum (map count cs)
    -- (pair, parent position, position), leaves used so far on the left
    place _ _ _ [] = []
    place d from a (t@(Plane k cs) : ts) =
      let w = count t
          here = (mid a w, 22 + gap * d)
      in (k, from, here) : place (d + 1) here a cs ++ place d from (a + w) ts
    placed = place 1 rootAt 0 forest
    edges = [ seg (if k == sel then "edge sel" else "edge") a b | (k, a, b) <- placed ]
    nodes = [ node act sel k b | (k, _, b) <- placed ]

-- | The binary tree; a node's column is its place in the in-order walk.
binView :: (Int -> a) -> Int -> Path -> View c p m a
binView act sel p = frame 360 210 "obj" "Binary tree" (edges ++ nodes)
  where
    n = semilength p
    t0 = binTree p
    depth Leaf = 0 :: Int
    depth (Bin _ l r) = 1 + max (depth l) (depth r)
    size Leaf = 0
    size (Bin _ l r) = 1 + size l + size r :: Int
    gap = min 48 (170 `div` max 1 (depth t0 - 1))
    place _ _ _ Leaf = []
    place d from a (Bin k l r) =
      let i = a + size l
          here = (column n i, 20 + gap * d)
      in (k, from, here) : place (d + 1) (Just here) a l ++ place (d + 1) (Just here) (i + 1) r
    placed = place 0 Nothing 0 t0
    edges = [ seg "edge" a b | (_, Just a, b) <- placed ]
    nodes = [ node act sel k b | (k, _, b) <- placed ]

-- | A polygon with n+2 sides cut into n triangles.
triangulation :: (Int -> a) -> Int -> Path -> View c p m a
triangulation act sel p = frame 360 210 "obj" "Triangulated polygon" (map tri (triangles p) ++ [base])
  where
    m = semilength p + 2
    -- vertex 0 at the bottom left, then clockwise; the base joins the last to the first
    at i = (180 + round (92 * cos a), 106 - round (92 * sin a)) :: (Int, Int)
      where a = -pi / 2 - pi / fromIntegral m - 2 * pi * fromIntegral i / fromIntegral m :: Double
    base = seg "base" (at 0) (at (m - 1))
    tri (k, (a, b, c)) =
      let vs = map at [a, b, c]
          mean f = sum (map f vs) `div` 3
      in pick act sel k "tri" [ S.polygon_ [ SP.points_ (points vs) ], label "num" (mean fst, mean snd + 5) (n_ (k + 1)) ]

-- | A walk that dips below ground, before or after reflecting its tail.
walkView :: Bool -> Path -> View c p m a
walkView mirrored w = frame 640 470 "big" "A walk that goes below ground, and its mirror image" $
  [ group [ seg "guide" (px g 0, py g y) (px g 8, py g y) | y <- [-5 .. 4] ]
  , seg "ground" (px g 0 - 20, py g 0) (px g 8 + 20, py g 0)
  , seg "mirror" (px g 0 - 20, py g (-1)) (px g 8 + 20, py g (-1))
  , label "axis" (px g 8 + 30, py g 0 + 5) "0"
  , label "axis" (px g 8 + 30, py g (-1) + 5) "−1"
  , label "axis" (px g 8 + 30, py g (-2) + 5) "−2"
  ] ++ case firstBelow w of
    Nothing -> [ trail g (0, 0) w ]
    Just i ->
      let (before, after) = splitAt i w
          (now, other) = if mirrored then (drop i (reflectTail w), after) else (after, drop i (reflectTail w))
          end = if mirrored then -2 else 0
      in [ S.g_ [ P.class_ "ghost" ] [ trail g (i, -1) other ]
         , trail g (0, 0) before
         , trail g (i, -1) now
         , dots g "start" 6 [(0, 0)]
         , dots g "hit-point" 9 [(i, -1)]
         , dots g "end" 8 [(8, end)] ]
  where g = Geo 48 (320 - 48 * 4) 212

-- | The walks for n = 4 as dots, one row of 14 of them good; the current bad one marked.
oddsView :: Int -> View c p m a
oddsView cur = frame 360 150 "odds" "Of 70 walks, 14 stay above ground and 56 do not"
  [ circle (if r == 0 then "good" else if (r - 1) * 14 + c == cur then "bad current" else "bad") 8 (24 + 24 * c, 20 + 27 * r)
  | r <- [0 .. 4], c <- [0 .. 13] ]
