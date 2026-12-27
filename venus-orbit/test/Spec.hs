module Spec (main) where

import Calendar
import Control.Monad (unless)
import Orbit
import System.Exit (exitFailure)
import Transit

-- | NASA's catalogue (https://eclipse.gsfc.nasa.gov/transit/catalog/VenusCatalog.html):
-- the greatest transit, in universal time, and the separation in arcseconds.
catalogue :: [(Date, Double)]
catalogue =
  [ (Date 1032 5 24 (19 + 3 / 60), 373.4), (Date 1040 5 22 (12 + 23 / 60), 791.8)
  , (Date 1153 11 23 (20 + 38 / 60), 307.6)
  , (Date 1275 5 25 (22 + 37 / 60), 444.9), (Date 1283 5 23 (15 + 44 / 60), 733.6)
  , (Date 1396 11 23 (19 + 25 / 60), 424.3)
  , (Date 1518 5 26 (1 + 56 / 60), 505.3), (Date 1526 5 23 (19 + 11 / 60), 666.7)
  , (Date 1631 12 7 (5 + 19 / 60), 939.3), (Date 1639 12 4 (18 + 25 / 60), 523.6)
  , (Date 1761 6 6 (5 + 19 / 60), 570.4), (Date 1769 6 3 (22 + 25 / 60), 609.3)
  , (Date 1874 12 9 (4 + 7 / 60), 829.9), (Date 1882 12 6 (17 + 6 / 60), 637.3)
  , (Date 2004 6 8 (8 + 20 / 60), 626.9), (Date 2012 6 6 (1 + 29 / 60), 554.4)
  , (Date 2117 12 11 (2 + 48 / 60), 723.6), (Date 2125 12 8 (16 + 1 / 60), 736.4)
  ]

main :: IO ()
main = do
  let found = transits meetings
      errors = [ (24 * (middle x - fromDate d), 3600 * separation x - s) | (x, (d, s)) <- zip found catalogue ]
      near e a b = abs (a - b) < (e :: Double)
      every8 = [ met (meeting (k + 5)) - met (meeting k) | k <- [-600, -500 .. 100] ]
      checks =
        [ ("J2000", fromDate (Date 2000 1 1 12) == 0)
        , ("calendar reform", fromDate (Date 1582 10 15 0) - fromDate (Date 1582 10 4 0) == 1)
        , ("Julian day of 1 January 1000", fromDate (Date 1000 1 1 0) == 2086307.5 - 2451545)
        , ("dates", and [ fromDate (toDate t) == t | n <- [-3660 .. 740 :: Int], let t = 100 * fromIntegral n + 0.25 ])
        , ("first and last days", and [ toDate (fromDate d) == d | y <- [1000, 1100, 1582, 1583, 1900, 2000, 2004, 2200], (m, n) <- [(1, 1), (2, 28), (3, 1), (12, 31)], let d = Date y m n 0 ])
        , ("years", and [ near 1e-6 (fromYear (toYear t)) t | n <- [-365 .. 73 :: Int], let t = 1000 * fromIntegral n ])
        , ("transits: how many", length found == length catalogue)
        , ("transits: when", all (near 0.5 0 . fst) errors)
        , ("transits: separation", all (near 15 0 . snd) errors)
        , ("meetings in order", and [ near 6 (met b - met a) synodic | (a, b) <- zip meetings (drop 1 meetings) ])
        , ("Venus is in front of the Sun at a meeting", all (\m -> let s = sight (met m) in near 1e-3 (east s) 0 && venusDist s < 0.3) (take 50 meetings))
        , ("last meeting", and [ lastMeeting (met m + 0.01) == number m && lastMeeting (met m - 0.01) == number m - 1 | m <- take 20 meetings ])
        , ("five meetings take 8 years less 2.4 days", all (near 1 (8 * 365.25 - 2.4)) every8)
        , ("misses reach 8 to 9 degrees", let w = maximum (map (abs . miss) meetings) in w > 8 && w < 9)
        , ("Venus stays within 48 degrees", all (\n -> abs (east (sight (7 * fromIntegral n))) < 48) [0 .. 999 :: Int])
        , ("on the ellipse", let { V3 x y _ = position venus 1234; V3 p q _ = onEllipse (ellipse venus 1234) (atan2 y x * 180 / pi) } in near 1e-3 x p && near 1e-3 y q)
        , ("node", all (\t -> let { e = ellipse venus t; V3 _ _ z = onEllipse e (ascending t); V3 _ _ up = onEllipse e (ascending t + 90) } in near 3e-3 z 0 && up > 0) [begin, 0, end])
        , ("pace", pace found 1000 (middle (head found)) < 0.1 && pace found 1000 0 == 1000)
        ]
  mapM_ (\(name, ok) -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ name)) checks
  unless (all snd checks) exitFailure
