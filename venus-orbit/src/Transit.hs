-- | Meetings, when Venus overtakes the Earth on the inside (inferior
-- conjunctions), and transits, the few of them where it crosses the Sun.
module Transit
  ( Meeting (..), meeting, lastMeeting, meetings, synodic
  , Transit (..), transits, closest, firstYear, lastYear, begin, end
  , pace
  ) where

import Calendar
import Orbit

-- | The time that the app covers.
firstYear, lastYear :: Int
firstYear = 1000
lastYear = 2200

begin, end :: Days
begin = fromYear (fromIntegral firstYear)
end = fromYear (fromIntegral lastYear)

data Meeting = Meeting
  { number :: !Int          -- ^ 0 is the transit of 2004
  , met :: !Days
  , miss :: !Double       -- ^ how far north of the Sun's centre Venus passes, in degrees
  } deriving (Show, Eq)

-- | Average days between meetings.
synodic :: Double
synodic = 583.9214

meeting :: Int -> Meeting
meeting k = Meeting k t (north (sight t))
  where
    t = refine (refine (refine (1619.85 + synodic * fromIntegral k)))
    -- Venus gains about 0.6165 degrees per day on the Earth
    refine x = x - ahead x / 0.6165
    ahead x = asin ((ex * vy - ey * vx) / sqrt ((ex * ex + ey * ey) * (vx * vx + vy * vy))) * 180 / pi
      where
        V3 vx vy _ = position venus x
        V3 ex ey _ = position earth x

-- | The number of the last meeting before a moment.
lastMeeting :: Days -> Int
lastMeeting t = last [ k | k <- [guess - 1 .. guess + 1], k == guess - 1 || met (meeting k) <= t ]
  where guess = floor ((t - 1619.85) / synodic)

meetings :: [Meeting]
meetings = takeWhile ((< end) . met) (map meeting [lastMeeting begin + 1 ..])

data Transit = Transit
  { middle :: !Days         -- ^ when Venus is closest to the centre of the Sun
  , separation :: !Double   -- ^ how close, in degrees
  } deriving (Show, Eq)

-- | The transits among some meetings.
transits :: [Meeting] -> [Transit]
transits ms = [ x | m <- ms, abs (miss m) < 0.5, let x = closest m, crosses x ]
  where crosses x = let s = sight (middle x) in separation x < sunRadius s + venusRadius s

closest :: Meeting -> Transit
closest m = Transit t (sqrt (east s * east s + north s * north s))
  where
    -- Venus moves in an almost straight line for these few hours
    (a, b) = (sight (met m - 0.1), sight (met m + 0.1))
    (vx, vy) = ((east b - east a) / 0.2, (north b - north a) / 0.2)
    (x, y) = ((east a + east b) / 2, (north a + north b) / 2)
    t = met m - (x * vx + y * vy) / (vx * vx + vy * vy)
    s = sight t

-- | The speed of the animation in days per second, given the chosen one.
-- A transit takes hours, which is less than one frame even at the lowest
-- speed.  So slow down on the way to it, cross the Sun in a few seconds, and
-- speed up again.
pace :: [Transit] -> Double -> Days -> Double
pace xs chosen t = minimum (chosen : [ max 0.08 (3 * (abs (t - middle x) - 0.16)) | x <- xs ])
