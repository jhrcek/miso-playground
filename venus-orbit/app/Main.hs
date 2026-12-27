{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Calendar
import Control.Monad (unless, when)
import Draw
import Miso hiding (begin, end, (!!))
import qualified Miso.CSS as CSS
import Miso.DSL (fromJSValUnchecked, jsg1, (!))
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P
import Miso.Lens
import Miso.String (fromMisoStringEither)
import Miso.Subscription.RAF (rAFSub)
import Orbit
import Transit

data Model = Model
  { _time :: Days
  , _playing :: Bool
  , _speed :: Int          -- ^ in tenths of a year per second
  , _slow :: Bool          -- ^ slow down at transits
  , _zoom :: Zoom
  , _frame :: Maybe Double -- ^ when the last frame was drawn, in milliseconds
  , _visit :: Int          -- ^ index into 'visits'
  } deriving (Show, Eq)

time :: Lens Model Days
time = lens _time (\m x -> m { _time = x })

playing :: Lens Model Bool
playing = lens _playing (\m x -> m { _playing = x })

speed :: Lens Model Int
speed = lens _speed (\m x -> m { _speed = x })

slow :: Lens Model Bool
slow = lens _slow (\m x -> m { _slow = x })

zoom :: Lens Model Zoom
zoom = lens _zoom (\m x -> m { _zoom = x })

frame :: Lens Model (Maybe Double)
frame = lens _frame (\m x -> m { _frame = x })

visit :: Lens Model Int
visit = lens _visit (\m x -> m { _visit = x })

data Action
  = Init
  | Started Bool
  | Tick Double
  | Toggle
  | Seek MisoString
  | Speed MisoString
  | Slow Bool
  | SetZoom Zoom
  | GoTo Days              -- ^ a transit
  | Show Days Int Bool     -- ^ a scene for the text: when, how fast, playing
  | Visit Int

main :: IO ()
main = startApp defaultEvents app

app :: App Model Action
app = (component (Model (fromYear 2003.2) False 5 True Auto Nothing 8) update_ view_) { mount = Just Init }

update_ :: Action -> Effect context props Model Action
update_ = \case
  Init -> io (Started <$> prefersMotion)
  Started motion -> when motion play
  Tick now -> do
    before <- use frame
    frame .= Just now
    t <- use time
    v <- paceOf <$> get
    on <- use playing
    let t' = t + v * maybe 0 (\b -> max 0 (min 0.1 ((now - b) / 1000))) before
    when on $
      if t' >= end then time .= end >> pause else time .= t'
  Toggle -> do
    on <- use playing
    if on then pause else do
      t <- use time
      when (t >= end) (time .= begin)
      play
  Seek s -> number_ s (\y -> time .= max begin (min end (fromYear y)))
  Speed s -> number_ s (\x -> speed .= max 1 (min 100 (round (x * 10))))
  Slow b -> slow .= b
  SetZoom z -> zoom .= z
  GoTo t -> do
    -- when playing, start a little earlier to see Venus arrive
    on <- use playing
    time .= if on then t - 4 else t
  Show t v on -> do
    time .= t
    speed .= v
    slow .= True
    zoom .= Auto
    if on then play else pause
    io_ (scrollIntoView "stage")
  Visit i -> visit .= i
  where
    play = do
      frame .= Nothing
      playing .= True
      startSub ("frames" :: MisoString) (rAFSub Tick)
    pause = do
      playing .= False
      stopSub ("frames" :: MisoString)
    number_ s f = either (const (pure ())) f (fromMisoStringEither s)

prefersMotion :: IO Bool
prefersMotion = do
  query <- jsg1 "matchMedia" ("(prefers-reduced-motion: reduce)" :: MisoString)
  not <$> (fromJSValUnchecked =<< query ! ("matches" :: MisoString))

-- | Days per second.
paceOf :: Model -> Double
paceOf m = pace (if _slow m then allTransits else []) (chosenPace m) (_time m)

chosenPace :: Model -> Double
chosenPace m = fromIntegral (_speed m) * 36.525

-- | The transits, eight years apart if there are two.
visits :: [[Transit]]
visits = go allTransits
  where
    go (a : b : xs) | middle b - middle a < 3000 = [a, b] : go xs
    go (a : xs) = [a] : go xs
    go [] = []

-- View ----------------------------------------------------------------------

type V context props = View context props Model Action

view_ :: Model -> V context props
view_ m = H.div_ []
  [ H.header_ [ P.class_ "intro" ]
      [ H.h1_ [] [ "Why Venus so rarely crosses the Sun" ]
      , H.p_ [ P.class_ "lede" ]
          [ "Transits of Venus come in pairs, eight years apart. Then more than a century goes by without one. "
          , "All it takes is two orbits, slightly tilted, and a near coincidence between two years." ]
      ]
  , H.main_ []
      [ H.div_ [ P.id_ "stage" ] [ views m, controls m, timeline m ]
      , why
      , eightYears (_visit m)
      , facts
      ]
  ]

views :: Model -> V c p
views m = H.div_ [ P.class_ "views" ]
  [ H.figure_ []
      [ H.div_ [ P.class_ "bar" ] [ H.h2_ [] [ "From above" ] ]
      , aboveView t
      , H.figcaption_ []
          [ "Orbits and Sun to scale, planets enlarged. Venus is north of the Earth's plane on the solid half of its orbit and south of it on the dashed half. "
          , "The five spokes are the last five meetings." ]
      ]
  , H.figure_ []
      [ H.div_ [ P.class_ "bar" ]
          [ H.h2_ [] [ "From the Earth" ]
          , H.div_ [ P.class_ "zooms", P.role_ "group", P.aria_ "label" "Zoom" ]
              [ toggle (z == _zoom m) (SetZoom z) s | (z, s) <- [(Auto, "Auto"), (Swing, "±50°"), (Pass, "±10°"), (Disc, "±0.5°")] ] ]
      , earthView (_zoom m) t
      , H.figcaption_ []
          [ text (story t)
          , if venusEnlarged (field (_zoom m) t) (sight t) then " Venus is enlarged here, the Sun is not." else " Sun and Venus are to scale." ]
      ]
  ]
  where t = _time m

-- | What happened at the last meeting.
story :: Days -> MisoString
story t
  | separation_ < sunRadius s + venusRadius s && venusDist s < sunDist s = "Venus is crossing the Sun right now."
  | hit = "At the last meeting, in " <> when_ <> ", Venus crossed the Sun."
  | otherwise = "At the last meeting, in " <> when_ <> ", Venus passed " <> dec 1 (abs o) <> "° "
      <> (if o > 0 then "above" else "below") <> " the Sun's centre."
  where
    s = sight t
    separation_ = sqrt (east s * east s + north s * north s)
    m = meetingAt (lastMeeting t)
    o = miss m
    d = toDate (met m)
    when_ = monthName (month d) <> " " <> ms (year d)
    hit = any (\x -> abs (middle x - met m) < 2) allTransits

controls :: Model -> V c p
controls m = H.div_ [ P.class_ "controls" ]
  [ H.button_ [ P.type_ "button", P.class_ "primary play", E.onClick Toggle ] [ if _playing m then "Pause" else "Play" ]
  , jump "← Transit" "Previous transit" (reverse (takeWhile (< t - 5) times))
  , jump "Transit →" "Next transit" (dropWhile (< t + 5) times)
  , H.div_ [ P.class_ "date" ]
      [ H.strong_ [] [ text (ms (day d) <> " " <> monthName (month d) <> " " <> ms (year d)) ]
      , H.span_ [] [ text (if near then "about " <> ms (floor (hour d) :: Int) <> ":00 UT" else "") ] ]
  , H.label_ [ P.class_ "speed" ]
      [ H.span_ [] [ "Speed: ", H.b_ [] [ text (dec 1 (fromIntegral (_speed m) / 10)) ], " years per second" ]
      , H.input_ [ P.type_ "range", P.id_ "speed", P.min_ "0.1", P.max_ "10", P.step_ "0.1", P.value_ (dec 1 (fromIntegral (_speed m) / 10)), E.onInput Speed ] ]
  , H.label_ [ P.class_ "check" ]
      [ H.input_ [ P.type_ "checkbox", P.id_ "slow", P.checked_ (_slow m), E.onChecked (\(Checked b) -> Slow b) ]
      , H.span_ [ P.class_ (if _playing m && paceOf m < chosenPace m then "slowing" else "") ] [ "Slow down for transits" ] ]
  ]
  where
    t = _time m
    d = toDate t
    times = map middle allTransits
    near = any (\x -> abs (x - t) < 1) times
    jump s name = \case
      (x : _) -> H.button_ [ P.type_ "button", P.aria_ "label" name, E.onClick (GoTo x) ] [ s ]
      [] -> H.button_ [ P.type_ "button", P.aria_ "label" name, P.disabled_ ] [ s ]

timeline :: Model -> V c p
timeline m = H.div_ [ P.class_ "timeline" ]
  [ H.p_ [ P.class_ "caption" ]
      [ "Each dot is a meeting, when Venus overtakes the Earth. Its height shows how far above or below the Sun Venus passes. The yellow line is as thick as the Sun: "
      , H.b_ [] [ "only dots on that line are transits" ], ". Click or drag anywhere to travel in time." ]
  , H.div_ [ P.class_ "centuries", P.aria_ "hidden" "true" ]
      [ H.span_ [ at (fromIntegral y) ] [ text (ms y) ] | y <- [firstYear, firstYear + 200 .. lastYear] ]
  , H.div_ [ P.class_ "slider" ]
      [ strandsView (lastMeeting t `mod` 5)
      , H.div_ [ P.class_ "rail" ] [ H.i_ [ at (toYear (middle x)) ] [] | x <- allTransits ]
      , H.input_ [ P.type_ "range", P.id_ "year", P.aria_ "label" "Year"
                 , P.min_ (ms firstYear), P.max_ (ms lastYear), P.step_ "0.1", P.value_ (dec 1 (toYear t)), E.onInput Seek ]
      ]
  , H.div_ [ P.class_ "marks" ]
      [ H.div_ [ at (sum (map (toYear . middle) v) / fromIntegral (length v)) ]
          [ H.button_ [ P.type_ "button", P.class_ (if abs (t - middle x) < 200 then "on" else ""), P.aria_ "label" ("Transit of " <> yearOf x), E.onClick (GoTo (middle x)) ] [ text (yearOf x) ] | x <- v ]
      | v <- visits ]
  ]
  where
    t = _time m
    at y = CSS.style_ [ "left" =: (dec 3 ((y - fromIntegral firstYear) / fromIntegral (lastYear - firstYear) * 100) <> "%") ]

why :: V c p
why = H.section_ [ P.class_ "steps" ]
  [ H.h2_ [] [ "Where the pattern comes from" ]
  , H.ol_ []
      [ step "Venus overtakes us every 19 months"
          "Venus is closer to the Sun and moves faster, so it laps the Earth every 584 days. If both orbits lay in one plane, every one of these meetings would be a transit."
          "Show an ordinary meeting" (Show (met (meetingAt 12)) 5 False)
      , step "The orbit of Venus is tilted"
          "By only 3.4°, but the Sun is just half a degree wide. At most meetings Venus passes above or below it, by up to almost 9°. The planes cross along one line, the dotted one in the view from above. Only a meeting close to that line is a transit, and the Earth is there around early June and early December."
          "Play the pair of 2004 and 2012" (Show (fromYear 2003.9) 5 True)
      , step "Eight years later, everything is almost the same"
          "Five meetings take 8 years less 2.4 days. So every fifth meeting happens in nearly the same place, and the five spokes barely move. If one of them is on the line now, it is still close enough eight years later. After another eight years it is not."
          "Play 2012 to 2020 to see it miss" (Show (fromYear 2012.3) 10 True)
      , step "Then the next spoke has to get there"
          "Each spoke turns by 2.4° in eight years. The spokes are 72° apart and the line has two ends, so one arrives after every 36° of turning. That takes about 120 years, from one pair to the next."
          "Watch the spokes turn" (Show (fromYear 2013) 40 True)
      ]
  ]
  where
    step t s b a = H.li_ [] [ H.h3_ [] [ t ], H.p_ [] [ s ], H.button_ [ P.type_ "button", E.onClick a ] [ text b ] ]

eightYears :: Int -> V c p
eightYears i = H.section_ []
  [ H.h2_ [] [ "Why two, and never three" ]
  , H.p_ [ P.class_ "prose" ]
      [ "Here are the paths of Venus at four meetings, each eight years after the one before. From one to the next, the path moves by 60 to 80% of the Sun's width. "
      , "So two can cross the Sun, but a third never fits. If one path runs close to the middle, both its neighbours miss: 1153 and 1396 had no partner." ]
  , H.div_ [ P.class_ "zooms chooser", P.role_ "group", P.aria_ "label" "Transits" ]
      [ toggle (j == i) (Visit j) (mconcat (yearOf (head v) : [ ", " <> yearOf x | x <- drop 1 v ])) | (j, v) <- zip [0 ..] visits ]
  , tracksView [ k | k <- [n - 5, n .. n + 10], k <= n + 5 * length v ]
  ]
  where
    v = visits !! i
    n = lastMeeting (middle (head v) + 3)

facts :: V c p
facts = H.section_ [ P.class_ "facts" ]
  [ H.h2_ [] [ "The numbers" ]
  , H.p_ [ P.class_ "prose" ]
      [ "The Earth goes around the Sun in ", b "365.26 days", ", at an average distance of 149.6 million km. Venus needs only ", b "224.70 days"
      , ", at 108.2 million km. Venus therefore gains a full lap every ", b "583.92 days", ", about 19 months. Thirteen years on Venus are almost exactly eight on the Earth, which is why the meetings repeat so closely. "
      , "The orbit of Venus is tilted by ", b "3.39°", " to that of the Earth." ]
  , H.p_ [ P.class_ "prose" ]
      [ "During a transit, Venus looks like a black dot about ", b "1/32 as wide as the Sun", ". It takes ", b "up to 8 hours", " to cross, depending on how close to the middle it passes. The transit of 2012 took 6 hours and 40 minutes; the one of 1631, close to the edge, took about 3." ]
  , H.p_ [ P.class_ "prose" ]
      [ "The gaps between transits are currently ", b "8, 105.5, 8 and 121.5 years", ", which adds up to a cycle of ", b "243 years"
      , ". The two long gaps differ because the orbits are not perfect circles. The last transit was on 6 June 2012, and the next one is on ", b "11 December 2117", "." ]
  , H.p_ [ P.class_ "caption" ]
      [ "Positions come from the "
      , H.a_ [ P.href_ "https://ssd.jpl.nasa.gov/planets/approx_pos.html" ] [ "orbital elements published by JPL" ]
      , ". All 18 transits shown agree with "
      , H.a_ [ P.href_ "https://eclipse.gsfc.nasa.gov/transit/catalog/VenusCatalog.html" ] [ "NASA's catalogue" ]
      , " to within half an hour. Dates before 15 October 1582 are in the Julian calendar." ]
  ]
  where b s = H.b_ [] [ s ]

toggle :: Bool -> Action -> MisoString -> V c p
toggle on a s = H.button_ [ P.type_ "button", P.class_ (if on then "on" else ""), P.aria_ "pressed" (if on then "true" else "false"), E.onClick a ] [ text s ]

yearOf :: Transit -> MisoString
yearOf = ms . year . toDate . middle

monthName :: Int -> MisoString
monthName i = ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"] !! (i - 1)
