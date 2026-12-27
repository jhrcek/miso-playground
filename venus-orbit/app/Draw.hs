{-# LANGUAGE OverloadedStrings #-}
-- | SVG drawings.
module Draw
  ( Zoom (..), aboveView, earthView, field, venusEnlarged, strandsView, tracksView
  , allTransits, meetingAt, dec
  ) where

import qualified Data.IntMap as IM
import Miso hiding ((!!))
import qualified Miso.Html.Property as P
import qualified Miso.Svg.Element as S
import qualified Miso.Svg.Property as SP
import Calendar
import Orbit
import Transit

data Zoom = Auto | Swing | Pass | Disc deriving (Show, Eq)

-- Computed once --------------------------------------------------------------

allTransits :: [Transit]
allTransits = transits meetings

type Track = [(Double, Double)]

-- | The meetings, a few more on both sides, and the tracks of Venus: first
-- close to the Sun, then all the way from behind the Sun to behind it again.
-- The long ones are kept as finished paths for the widest view, for speed.
table :: IM.IntMap (Meeting, Track, MisoString)
table = IM.fromList ([ (k, entry (meeting k)) | k <- [first - 10 .. first - 1] ] ++ [ (number m, entry m) | m <- meetings ] ++ [ (k, entry (meeting k)) | k <- [final + 1 .. final + 2] ])
  where
    first = number (head meetings)
    final = number (last meetings)
    entry m = (m, track m near, trackPath swing (track m (map negate (reverse far) ++ near ++ far)))
    track m days = [ (east s, north s) | d <- days, let s = sight (met m + d) ]
    near = [-11, -8, -5.5, -3.5, -2, -1, -0.4, 0, 0.4, 1, 2, 3.5, 5.5, 8, 11]
    -- closer together where Venus turns around, 72 days from the meeting
    far = [15, 20, 25, 31, 37, 43, 49, 55, 61, 67, 73, 80, 88, 97, 108, 120, 135, 150, 170, 190, 215, 240, 265, synodic / 2]

meetingAt :: Int -> Meeting
meetingAt k = maybe (meeting k) (\(m, _, _) -> m) (IM.lookup k table)

-- | The path of a track in a view of that many degrees.
trackAt :: Double -> Int -> MisoString
trackAt f k = maybe "" (\(_, near, full) -> if f == swing then full else trackPath f near) (IM.lookup k table)

trackPath :: Double -> Track -> MisoString
trackPath f = poly . map (inView f)

-- | From degrees east and north of the Sun to a place in the view from the Earth.
inView :: Double -> (Double, Double) -> (Double, Double)
inView f (x, y) = (500 - 500 / f * x, 500 - 500 / f * y)

-- | The widest view: Venus is never further from the Sun than 48 degrees.
swing :: Double
swing = 50

-- Helpers --------------------------------------------------------------------

-- | A number with some decimals.
dec :: Int -> Double -> MisoString
dec n x = ms ((if x < 0 && r /= 0 then "-" else "") ++ show whole ++ (if n > 0 then '.' : replicate (n - length s) '0' ++ s else ""))
  where
    r = round (abs x * 10 ^ n) :: Integer
    (whole, part) = r `divMod` (10 ^ n)
    s = show part

p1 :: Double -> MisoString
p1 = dec 1

poly :: [(Double, Double)] -> MisoString
poly ps = "M" <> mconcat [ p1 x <> " " <> p1 y <> " " | (x, y) <- ps ]

path :: MisoString -> MisoString -> View c p m a
path cls d = S.path_ [ P.class_ cls, SP.d_ d ]

line :: MisoString -> (Double, Double) -> (Double, Double) -> View c p m a
line cls a b = path cls (poly [a, b])

circle :: MisoString -> Double -> (Double, Double) -> View c p m a
circle cls r (x, y) = S.circle_ [ P.class_ cls, SP.cx_ (dec 2 x), SP.cy_ (dec 2 y), SP.r_ (dec 2 r) ]

label :: MisoString -> (Double, Double) -> MisoString -> View c p m a
label cls (x, y) s = S.text_ [ P.class_ cls, SP.x_ (p1 x), SP.y_ (p1 y) ] [ text s ]

square :: MisoString -> MisoString -> [View c p m a] -> View c p m a
square cls name = S.svg_ [ SP.viewBox_ "0 0 1000 1000", P.class_ ("sky " <> cls), P.role_ "img", P.aria_ "label" name ]

-- From above ----------------------------------------------------------------

-- | The orbits from the north, to scale: the Sun has its true size.
aboveView :: Days -> View c p m a
aboveView t = square "above" "The orbits of Venus and the Earth from above"
  [ line "crossing" (polar 477 up) (polar hole up)
  , line "crossing" (polar hole (up + 180)) (polar 477 (up + 180))
  , label "note" (polar 465 (up + 9)) "December"
  , label "note" (polar 477 (up + 189)) "June"
  , path "earth-orbit" (loop e 0 360)
  , path "venus-orbit" (loop v up (up + 180))
  , path "venus-orbit below" (loop v (up + 180) (up + 360))
  , S.g_ [] (concat [ spoke i (meetingAt (now - i)) | i <- [4, 3 .. 0] ])
  , line "sightline" earthPos venusPos
  , circle "sun" (0.0046505 * unit) (500, 500)
  , label "note sun-note" (500, 540) "Sun"
  , circle "venus" 9 venusPos
  , circle "earth" 11 earthPos
  , label "name" (above venusPos) "Venus"
  , label "name" (above earthPos) "Earth"
  ]
  where
    unit = 435
    hole = 28                    -- keeps lines away from the tiny Sun
    now = lastMeeting t
    up = ascending t
    (v, e) = (ellipse venus t, ellipse earth t)
    place (V3 x y _) = (500 + unit * x, 500 - unit * y)
    polar r a = (500 + r * cosd a, 500 - r * sind a)
    venusPos = place (position venus t)
    earthPos = place (position earth t)
    above (x, y) = (min 930 (max 70 x), y - 20)
    -- elliptical arcs of at most 90 degrees
    loop o a b = poly [corner a] <> mconcat [ arc <> p1 x <> " " <> p1 y | i <- [1 .. 4 :: Int], let (x, y) = corner (a + (b - a) * fromIntegral i / 4) ]
      where
        corner = place . onEllipse o
        arc = "A" <> dec 2 (unit * axis o) <> " " <> dec 2 (unit * axis o * sqrt (1 - ecc o * ecc o)) <> " " <> p1 (negate (periLong o)) <> " 0 0 "
    spoke i m = [ line (cls <> " age" <> ms i) (500 + hole / far * (x - 500), 500 + hole / far * (y - 500)) (x, y)
                , circle (cls <> "-dot age" <> ms i) 6 (place (position venus (met m))) ]
      where
        (x, y) = place (position earth (met m))
        far = unit                 -- near enough: the Earth's orbit is almost a circle
        cls = if any (\x -> abs (middle x - met m) < 2) allTransits then "spoke hit" else "spoke"

-- From the Earth ------------------------------------------------------------

-- | Degrees from the centre of the view to its edge.
field :: Zoom -> Days -> Double
field z t = case z of
  Swing -> swing
  Pass -> 10
  Disc -> 0.5
  Auto -> max 0.5 (minimum (10 : [ 2.2 * abs (t - middle x) + 0.15 | x <- allTransits ]))

venusEnlarged :: Double -> Sight -> Bool
venusEnlarged f s = venusRadius s * 500 / f < minVenus

minVenus :: Double
minVenus = 5

-- | North is up, so east is to the left.
earthView :: Zoom -> Days -> View c p m a
earthView z t = square "from-earth" "The Sun and Venus as seen from the Earth"
  ( line "plane" (0, 500) (1000, 500)
  : [ path ((if hits then "track hit age" else "track age") <> ms i) (trackAt f k)
    | i <- [4, 3 .. 0], let k = now - i, let hits = any (\x -> abs (middle x - met (meetingAt k)) < 2) allTransits ]
  ++ (if behind then [ planet, sun ] else [ sun, planet ])
  ++ [ label "name pointer" (if east s > 0 then 130 else 870, 480)
         (if east s > 0 then "← Venus " <> dec 0 (east s) <> "°" else "Venus " <> dec 0 (negate (east s)) <> "° →")
     | abs (east s) > f ]
  ++ [ line "ruler" (40, 950) (40 + rule * scale, 950), label "note ruler-note" (40, 930) (dec (if rule < 1 then 1 else 0) rule <> "°") ]
  )
  where
    s = sight t
    f = field z t
    scale = 500 / f
    whole = f == swing
    -- the newest track is the one that Venus is on: include it from its start
    now = lastMeeting (t + (if whole then synodic / 2 else 11))
    behind = venusDist s > sunDist s
    sun = circle "sun" (scale * sunRadius s) (500, 500)
    apart = sqrt (east s * east s + north s * north s)
    planet = circle (if not behind && apart < sunRadius s + venusRadius s then "venus dark" else "venus")
      (max minVenus (scale * venusRadius s)) (inView f (east s, north s))
    rule = last (0.1 : [ r | r <- [0.2, 0.5, 1, 2, 5, 10], r * scale <= 250 ])

-- All meetings --------------------------------------------------------------

-- | Each meeting is a dot, at the height at which Venus passes the Sun.  Every
-- fifth meeting belongs to the same strand.
strandsView :: Int -> View c p m a
strandsView strand = S.svg_ [ SP.viewBox_ "0 0 1200 190", SP.preserveAspectRatio_ "none", P.class_ "strands", P.aria_ "hidden" "true" ]
  ( [ line "century" (x, 0) (x, 190) | x <- [200, 400 .. 1000] ]
  ++ [ S.rect_ [ P.class_ "sun-band", SP.x_ "0", SP.width_ "1200", SP.y_ "92.3", SP.height_ "5.4" ] ]
  ++ [ path (if i == strand then "strand on" else "strand") d | (i, d) <- strandPaths ]
  ++ [ path "transit-dots" transitDots ]
  )

strandPaths :: [(Int, MisoString)]
strandPaths = [ (i, dots [ (met m, miss m) | m <- meetings, number m `mod` 5 == i ]) | i <- [0 .. 4] ]

transitDots :: MisoString
transitDots = dots [ (met m, miss m) | m <- meetings, not (null (transits [m])) ]

dots :: [(Days, Double)] -> MisoString
dots ps = mconcat [ "M" <> p1 (toYear t - fromIntegral firstYear) <> " " <> p1 (95 - 10 * o) <> "h0" | (t, o) <- ps ]

-- Eight years apart ----------------------------------------------------------

-- | The paths of Venus at meetings of one strand, close to the Sun.
tracksView :: [Int] -> View c p m a
tracksView ks = S.svg_ [ SP.viewBox_ "0 0 1000 720", P.class_ "sky tracks", P.role_ "img", P.aria_ "label" "Paths of Venus past the Sun, eight years apart" ]
  ( circle "sun" (scale * 0.264) (500, 360) : concatMap one ks )
  where
    scale = 470
    one k = [ line cls (at (-560)) (at 560), circle (cls <> "-dot") (scale * 0.0081) (xy c), label "name track-year" (fst (at (-400)), snd (at (-400)) - 14) (ms (year (toDate (met m)))) ]
      where
        m = meetingAt k
        c = sight (middle (closest m))
        (a, b) = (sight (met m - 0.2), sight (met m + 0.2))
        slope = (north b - north a) / (east b - east a)
        xy s = (500 - scale * east s, 360 - scale * north s)
        -- the point of the path that far to the right of the centre
        at x = (500 + x, 360 - scale * (north a + slope * (negate x / scale - east a)))
        cls = if null (transits [m]) then "path-miss" else "path-hit"
