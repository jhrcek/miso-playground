{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map as M
import Draw
import Dyck
import Miso hiding ((!!))
import qualified Miso.CSS as CSS
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P
import Miso.Lens
import qualified Miso.Mathml.Element as MM
import Miso.Random (replicateRM)
import qualified Miso.Mathml.Property as MP

data Stat = Peaks | Valleys | Height | Returns | Area deriving (Show, Eq)

data Model = Model
  { _path :: Path          -- ^ the path all sections share, never empty
  , _pair :: Int           -- ^ the selected matched pair
  , _stat :: Stat
  , _practice :: Bool      -- ^ hide the measurements until asked for
  , _revealed :: [Stat]    -- ^ the ones asked for, for the current path
  , _size :: Int           -- ^ n in the gallery
  , _groupBy :: Stat
  , _walk :: Int           -- ^ index into 'badWalks'
  , _mirrored :: Bool
  } deriving (Show, Eq)

path :: Lens Model Path
path = lens _path (\m x -> m { _path = x })

pair :: Lens Model Int
pair = lens _pair (\m x -> m { _pair = x })

stat :: Lens Model Stat
stat = lens _stat (\m x -> m { _stat = x })

practice :: Lens Model Bool
practice = lens _practice (\m x -> m { _practice = x })

revealed :: Lens Model [Stat]
revealed = lens _revealed (\m x -> m { _revealed = x })

size :: Lens Model Int
size = lens _size (\m x -> m { _size = x })

groupBy :: Lens Model Stat
groupBy = lens _groupBy (\m x -> m { _groupBy = x })

walk :: Lens Model Int
walk = lens _walk (\m x -> m { _walk = x })

mirrored :: Lens Model Bool
mirrored = lens _mirrored (\m x -> m { _mirrored = x })

data Action
  = SetPath Path
  | AskRandom
  | GotRandom Double
  | Pair Int
  | SetStat Stat
  | Practice Bool
  | SetSize Int
  | GroupBy Stat
  | NextWalk Int
  | Mirror

maxPairs :: Int
maxPairs = 8

badWalks :: [Path]
badWalks = filter (not . isDyck) (balancedWalks 4)

main :: IO ()
main = startApp (M.union defaultEvents mouseEvents) app

app :: App Model Action
app = component (Model (fromWord "UUDUUDDDUD") 0 Peaks False [] 4 Peaks 20 False) update_ view_

update_ :: Action -> Effect context props Model Action
update_ = \case
  SetPath p -> setPath p
  AskRandom -> io (GotRandom . sum <$> replicateRM 1)
  GotRandom r -> do
    old <- use path
    let ps = dyckPaths (semilength old)
        candidates = if length ps > 1 then filter (/= old) ps else ps
    setPath (candidates !! floor (r * fromIntegral (length candidates)))
  Pair k -> pair .= k
  SetStat s -> do
    stat .= s
    seen <- use revealed
    revealed .= s : filter (/= s) seen
  Practice b -> do
    practice .= b
    revealed .= []
  SetSize n -> size .= n
  GroupBy s -> groupBy .= s
  NextWalk d -> do
    i <- use walk
    walk .= (i + d) `mod` length badWalks
    mirrored .= False
  Mirror -> do
    b <- use mirrored
    mirrored .= not b
  where
    setPath p = do
      path .= p
      revealed .= []
      k <- use pair
      pair .= min k (semilength p - 1)

-- View ----------------------------------------------------------------------

type V context props = View context props Model Action

view_ :: Model -> V context props
view_ m = H.div_ []
  [ H.header_ [ P.class_ "intro" ]
      [ H.h1_ [] [ "Dyck paths" ]
      , H.p_ [ P.class_ "lede" ]
          [ "Walk along a mountain range. Every step goes "
          , H.b_ [ P.class_ "up-text" ] [ "up" ], " or ", H.b_ [ P.class_ "down-text" ] [ "down" ]
          , ". Start on the ground, end on the ground, and never go below it. That is a Dyck path." ]
      ]
  , toolbar p
  , H.main_ []
      [ reshape p
      , anatomy (_stat m) (if _practice m then Just (_revealed m) else Nothing) p
      , gallery (_size m) (_groupBy m) p
      , recursion p
      , reflection (_walk m) (_mirrored m)
      , disguises (_pair m) p
      ]
  ]
  where p = _path m

section :: MisoString -> [V c p] -> [V c p] -> V c p
section title prose figure = H.section_ []
  (H.div_ [ P.class_ "prose" ] (H.h2_ [] [ text title ] : prose) : figure)

para :: [V c p] -> V c p
para = H.p_ []

button :: Bool -> Action -> [Attribute Model Action] -> [V c p] -> V c p
button enabled act attrs = H.button_ ([ P.type_ "button", if enabled then E.onClick act else P.disabled_ ] ++ attrs)

-- | One of several mutually exclusive choices.
choice :: Bool -> Action -> [V c p] -> V c p
choice on' act = button True act [ P.classList_ [("choice", True), ("on", on')], P.aria_ "pressed" (if on' then "true" else "false") ]

word :: Path -> V c p
word p = H.span_ [ P.class_ "word" ]
  [ H.span_ [ P.class_ (if s == U then "up-text" else "down-text") ] [ text (ms (show s)) ] | s <- p ]

num :: Int -> V c p
num = text . ms

big :: Integer -> V c p
big = text . ms . show

-- | "1 peak", "2 peaks"
plural :: Int -> MisoString -> MisoString
plural 1 s = "1 " <> s
plural k s = ms k <> " " <> s <> "s"

toolbar :: Path -> V c p
toolbar p = H.div_ [ P.class_ "toolbar" ]
  [ H.div_ [ P.class_ "toolbar-inner" ]
      [ miniPath p
      , H.div_ [ P.class_ "toolbar-word" ] [ H.span_ [ P.class_ "hint" ] [ "Your path, used in every section" ], word p ]
      , H.div_ [ P.class_ "controls" ]
          [ button (n > 1) (SetPath (shrink p)) [ P.aria_ "label" "One pair fewer" ] [ "−" ]
          , H.span_ [ P.class_ "count" ] [ text (plural n "pair") ]
          , button (n < maxPairs) (SetPath (grow p)) [ P.aria_ "label" "One pair more" ] [ "+" ]
          , button True AskRandom [] [ "Random" ]
          ]
      ]
  ]
  where n = semilength p

-- 1 --------------------------------------------------------------------------

reshape :: Path -> V c p
reshape p = section "Reshape one yourself"
  [ para [ "Press ", H.b_ [] [ "▼" ], " to push a peak down, or ", H.b_ [] [ "▲" ]
         , " to lift a valley. Each press swaps two neighbouring steps, so the path still ends on the ground." ]
  , para [ "Peaks at height 1 have no button: pushing one down would dig below ground. "
         , "These small moves are enough to turn any Dyck path into any other of the same length." ]
  ]
  [ H.div_ [ P.class_ "stage" ]
      (frame bigW bigH "big" ("Dyck path " <> ms (toWord p))
        [ lattice g n, ground g n, trail g (0, 0) p, dots g "start" 7 [(0, 0), (2 * n, 0)] ]
      : [ button True (SetPath (flipAt i p))
            [ P.class_ "handle"
            , P.aria_ "label" ((if t == Peak then "Push down the peak at step " else "Lift the valley at step ") <> ms i)
            , CSS.style_ [ "left" =: percent (ox g + unit g * i) bigW, "top" =: percent (oy g - unit g * h) bigH ] ]
            [ if t == Peak then "▼" else "▲" ]
        | (i, h, t) <- turns p, canFlip i p ])
  , H.p_ [ P.class_ "caption" ]
      [ "Grey dots are all the points a path with ", text (plural n "pair"), " can reach: "
      , num n, " steps up, ", num n, " steps down, in ", big (catalan n), " possible orders." ]
  ]
  where
    n = semilength p
    g = bigGeo n
    percent a b = ms (show (fromIntegral (a * 10000 `div` b) / 100 :: Double)) <> "%"

-- 2 --------------------------------------------------------------------------

measure :: Stat -> Path -> Int
measure = \case
  Peaks -> length . peaks
  Valleys -> length . valleys
  Height -> height
  Returns -> length . returns
  Area -> length . areaCells

statName :: Stat -> MisoString
statName = ms . show

-- | In practice mode, only the given measurements are shown.
anatomy :: Stat -> Maybe [Stat] -> Path -> V c p
anatomy s practising p = section "Measure it"
  [ para [ "Five numbers describe the shape of a path. Choose one to see where it comes from, or switch to practice and work them out yourself first." ] ]
  [ H.div_ [ P.class_ "chooser" ]
      [ choice (not hiding) (Practice False) [ "Show answers" ], choice hiding (Practice True) [ "Practice" ] ]
  , H.div_ [ P.class_ "stats" ]
      [ if shown t
          then choice (s == t) (SetStat t) [ H.strong_ [] [ num (measure t p) ], H.span_ [] [ text (statName t) ] ]
          else button True (SetStat t) [ P.class_ "unknown", P.aria_ "label" ("Reveal: " <> statName t), P.aria_ "pressed" "false" ]
                 [ H.strong_ [] [ "?" ], H.span_ [] [ text (statName t) ] ]
      | t <- [Peaks, Valleys, Height, Returns, Area] ]
  , frame bigW bigH "big" (if shown s then statName s <> " of the path" else "The path") $
      (if shown s then under else []) ++ [ lattice g n, ground g n, trail g (0, 0) p ] ++ (if shown s then over else [])
  , H.p_ [ P.class_ "caption", P.aria_ "live" "polite" ]
      [ text (if shown s then explain else "Work out a number in your head, then press its card to check. The answers hide again when the path changes.") ]
  ]
  where
    hiding = practising /= Nothing
    shown t = maybe True (t `elem`) practising
    n = semilength p
    g = bigGeo n
    top = height p
    under = case s of
      Area -> [ cells g (areaCells p) ]
      _ -> []
    over = case s of
      Peaks -> [ dots g "mark" 12 (peaks p) ]
      Valleys -> [ dots g "mark" 12 (valleys p) ]
      Returns -> [ dots g "mark" 12 [ (x, 0) | x <- returns p ] ]
      Height -> [ dots g "mark" 12 [ (x, h) | (x, h) <- peaks p, h == top ]
                , label "level" (ox g - 10, oy g - unit g * top + 6) (ms top) ]
      Area -> []
    explain = case s of
      Peaks -> "A peak is an up step followed at once by a down step."
      Valleys -> "A valley is a down step followed at once by an up step. There is always one valley fewer than there are peaks."
      Height -> "The height is the highest level the path reaches."
      Returns -> "A return is a point where the path comes back to the ground. The end always counts, so there is at least one."
      Area -> "The area counts the diamonds between the path and the lowest possible one, UDUD…. Lifting a valley adds exactly one diamond."

-- 3 --------------------------------------------------------------------------

gallery :: Int -> Stat -> Path -> V c p
gallery n s mine = section "Count them all"
  [ para [ "How many Dyck paths have ", MM.math_ [] [ mi "n" ], " pairs of steps? These are the "
         , H.b_ [] [ "Catalan numbers" ], ", which grow by a factor that approaches 4." ]
  , para [ "Sort the paths by one of their measurements and the total splits into a pattern. Press any path to make it yours." ]
  ]
  [ H.div_ [ P.class_ "catalans" ]
      [ H.div_ [ P.classList_ [("on", k == n)] ]
          [ H.span_ [] [ "n = ", num k ]
          , if k >= 1 && k <= 5 then choice (k == n) (SetSize k) [ big (catalan k) ] else H.span_ [ P.class_ "plain" ] [ big (catalan k) ] ]
      | k <- [0 .. 8] ]
  , H.div_ [ P.class_ "chooser" ]
      (H.span_ [] [ "Sort by" ] : [ choice (s == t) (GroupBy t) [ text (statName t) ] | t <- [Peaks, Height, Returns, Area] ])
  , H.div_ [ P.class_ "rows" ]
      [ H.div_ [ P.class_ "row" ]
          [ H.div_ [ P.class_ "row-head" ] [ H.span_ [] [ text (rowName k) ], H.strong_ [] [ num (length ps) ] ]
          , H.div_ [ P.class_ "thumbs" ]
              [ button True (SetPath p) [ P.classList_ [("thumb-button", True), ("on", p == mine)], P.aria_ "label" (ms (toWord p)) ]
                  [ thumb p ] | p <- ps ] ]
      | k <- [minimum values .. maximum values], let ps = [ p | (v, p) <- zip values ps0, v == k ], not (null ps) ]
  , H.p_ [ P.class_ "caption" ] [ text (remark s) ]
  ]
  where
    ps0 = dyckPaths n
    values = map (measure s) ps0
    rowName k = case s of
      Height -> "height " <> ms k
      Area -> "area " <> ms k
      Returns -> plural k "return"
      Valleys -> plural k "valley"
      Peaks -> plural k "peak"
    -- of the values shown, to two decimals, as in "28 / 14 = 2"
    average =
      let total = sum values
          count = length values
          hundredths = (200 * total + count) `div` (2 * count)
          (whole, rest) = hundredths `divMod` 100
          decimals | rest == 0 = ""
                   | rest `mod` 10 == 0 = "." <> ms (rest `div` 10)
                   | rest < 10 = ".0" <> ms rest
                   | otherwise = "." <> ms rest
          equals = if hundredths * count == 100 * total then " = " else " ≈ "
      in ms total <> " / " <> ms count <> equals <> ms whole <> decimals
    remark = \case
      Peaks -> "Counts by peaks are the Narayana numbers. They read the same from both ends: as many paths have k peaks as have n + 1 − k."
      Height -> "Only one path has height 1, the zigzag, and only one has height n, the single mountain."
      Returns -> "Most paths come back to the ground only a few times. As n grows, the average approaches 3. For n = " <> ms n <> " the average is " <> average <> "."
      Area -> "Area runs from 0 for the zigzag to n(n − 1)/2 for the single mountain. Each row is one valley lift above the previous one."
      Valleys -> ""

-- 4 --------------------------------------------------------------------------

recursion :: Path -> V c p
recursion p = section "Take it apart"
  [ para [ "Find the first return to the ground. The steps before it are an up step, a smaller path ", tag "a" "A"
         , " riding one level higher, and a down step. What follows is another path, ", tag "b" "B", "." ]
  , para [ "Either part may be empty, and any two paths can be put together this way. So a path is either empty or "
         , H.span_ [ P.class_ "word" ] [ H.span_ [ P.class_ "up-text" ] [ "U" ], " A ", H.span_ [ P.class_ "down-text" ] [ "D" ], " B" ]
         , ", with nothing counted twice." ]
  ]
  [ frame bigW bigH "big" "The path split at its first return" $
      [ area "part-a" g 1 1 a, area "part-b" g (2 * k + 2) 0 b, lattice g n, ground g n, trail g (0, 0) p
      , dots g "mark" 12 [(2 * k + 2, 0)] ]
      ++ [ label "part-name" (mid 1 (2 * k), oy g + 28) "A" | k > 0 ]
      ++ [ label "part-name" (mid (2 * k + 2) (2 * j), oy g + 28) "B" | j > 0 ]
  , H.p_ [ P.class_ "caption" ]
      [ "Here A has ", text (plural k "pair"), " and B has ", text (plural j "pair"), ". Your path has ", num n
      , ", and one pair is the frame around A, so A and B always share ", num (n - 1), "." ]
  , H.h3_ [] [ "Adding up every split gives the next Catalan number" ]
  , H.div_ [ P.class_ "splits" ]
      ([ H.div_ [ P.classList_ [("split", True), ("on", i == k)] ]
          [ H.span_ [ P.class_ "split-sizes" ] [ "A ", num i, ", B ", num (n - 1 - i) ]
          , H.span_ [ P.class_ "bar" ] [ H.span_ [ CSS.style_ [ "width" =: (ms (show (ways i * 100 `div` most)) <> "%") ] ] [] ]
          , H.span_ [ P.class_ "split-count" ] [ big (catalan i), " × ", big (catalan (n - 1 - i)), " = ", H.b_ [] [ big (ways i) ] ] ]
       | i <- [0 .. n - 1] ]
      ++ [ H.div_ [ P.class_ "split total" ] [ H.span_ [] [ "All ", text (plural n "pair") ], H.span_ [] [], H.b_ [ P.class_ "split-count" ] [ big (catalan n) ] ] ])
  , H.div_ [ P.class_ "formula" ]
      [ MM.math_ [ MP.display_ "block" ]
          [ sub "C" [ mi "n" ], mo "="
          , MM.munderover_ [] [ mo "∑", MM.mrow_ [] [ mi "k", mo "=", mn "0" ], MM.mrow_ [] [ mi "n", mo "−", mn "1" ] ]
          , sub "C" [ mi "k" ], sub "C" [ mi "n", mo "−", mn "1", mo "−", mi "k" ] ] ]
  ]
  where
    n = semilength p
    g = bigGeo n
    (a, b) = maybe ([], []) id (firstReturn p)
    k = semilength a
    j = semilength b
    ways i = catalan i * catalan (n - 1 - i)
    most = maximum (map ways [0 .. n - 1])
    mid from len = ox g + unit g * from + unit g * len `div` 2
    tag c s = H.span_ [ P.class_ ("tag part-" <> c) ] [ s ]

-- 5 --------------------------------------------------------------------------

reflection :: Int -> Bool -> V c p
reflection i mir = section "Get the formula with a mirror"
  [ para [ "Drop the rule about the ground. Any order of ", MM.math_ [] [ mi "n" ], " ups and ", MM.math_ [] [ mi "n" ]
         , " downs is allowed, which gives ", MM.math_ [] [ binom [ mn "2", mi "n" ] [ mi "n" ] ], " walks. Now subtract the bad ones." ]
  , para [ "A bad walk must touch level −1. From its first touch onwards, reflect it in that level. It used to end at 0, so now it ends at −2." ]
  , para [ "This can be undone, because every walk that ends at −2 has to cross −1. So there are exactly as many bad walks as there are walks to −2, which have "
         , MM.math_ [] [ mi "n", mo "+", mn "1" ], " downs." ]
  ]
  [ H.div_ [ P.class_ "mirror-layout" ]
      [ walkView mir (badWalks !! i)
      , H.div_ [ P.class_ "mirror-side" ]
          [ H.div_ [ P.class_ "controls" ]
              [ button True Mirror [ P.class_ "primary" ] [ if mir then "Undo the reflection" else "Reflect the rest" ]
              , button True (NextWalk (-1)) [ P.aria_ "label" "Previous bad walk" ] [ "←" ]
              , button True (NextWalk 1) [ P.aria_ "label" "Next bad walk" ] [ "→" ] ]
          , H.p_ [ P.class_ "caption" ]
              [ "Bad walk ", num (i + 1), " of ", num (length badWalks), " for n = 4. It ends at "
              , H.b_ [] [ if mir then "−2" else "0" ], "." ]
          , oddsView i
          , H.p_ [ P.class_ "caption" ] [ "70 walks − 56 bad = 14 Dyck paths. In general, exactly one balanced walk in n + 1 is a Dyck path." ]
          ]
      ]
  , H.div_ [ P.class_ "formula" ]
      [ MM.math_ [ MP.display_ "block" ]
          [ sub "C" [ mi "n" ], mo "=", binom [ mn "2", mi "n" ] [ mi "n" ], mo "−", binom [ mn "2", mi "n" ] [ mi "n", mo "+", mn "1" ]
          , mo "=", MM.mfrac_ [] [ mn "1", MM.mrow_ [] [ mi "n", mo "+", mn "1" ] ], binom [ mn "2", mi "n" ] [ mi "n" ] ] ]
  ]

-- 6 --------------------------------------------------------------------------

disguises :: Int -> Path -> V c p
disguises sel p = section "Five faces of one object"
  [ para [ "Stand on an up step and look right. The first down step at your level is its partner. "
         , "These matched pairs translate a Dyck path into other objects, and each translation can be reversed. "
         , "That is why the Catalan numbers count all of them." ]
  , para [ "Point at a pair in any picture to find it in the others." ]
  ]
  [ H.div_ [ P.class_ "chooser" ]
      (H.span_ [] [ "Pair" ] : [ choice (k == sel) (Pair k) [ num (k + 1) ] | k <- [0 .. semilength p - 1] ])
  , H.div_ [ P.class_ "cards" ]
      [ card "Path" (levelLinks Pair sel p) "The dashed lines join partners at the same level."
      , card "Parentheses" (arcs Pair sel p) "Write ( for up and ) for down. Never going below ground means nothing closes before it opens."
      , card "Ordered tree" (planeView Pair sel p) "Walk around the tree, keeping it on your left. Up steps go away from the root and down steps go back. Height becomes depth."
      , card "Binary tree" (binView Pair sel p) "Take the path apart as U A D B. Put A on the left and B on the right, then repeat."
      , card "Triangulated polygon" (triangulation Pair sel p)
          ("Start with a triangle on the thick base. Its other two sides are the bases for A and B. The result cuts a polygon with "
            <> ms (semilength p + 2) <> " sides into " <> plural (semilength p) "triangle" <> ".")
      ]
  ]
  where
    card t v s = H.figure_ [] [ H.h3_ [] [ t ], v, H.figcaption_ [] [ text s ] ]

-- MathML -----------------------------------------------------------------------

mi, mo, mn :: MisoString -> V c p
mi s = MM.mi_ [] [ text s ]
mo s = MM.mo_ [] [ text s ]
mn s = MM.mn_ [] [ text s ]

sub :: MisoString -> [V c p] -> V c p
sub s i = MM.msub_ [] [ mi s, MM.mrow_ [] i ]

binom :: [V c p] -> [V c p] -> V c p
binom a b = MM.mrow_ [] [ bracket "(", MM.mfrac_ [ MP.linethickness_ "0" ] [ MM.mrow_ [] a, MM.mrow_ [] b ], bracket ")" ]
  -- drawn large, since brackets only stretch when a maths font is installed
  where bracket c = MM.mo_ [ P.class_ "bracket", MP.stretchy_ False ] [ text c ]
