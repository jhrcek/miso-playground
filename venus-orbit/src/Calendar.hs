-- | Dates as days since J2000 (1 January 2000, 12:00), the unit of time
-- everywhere in this app.  As usual in astronomy, dates before 15 October
-- 1582 are in the Julian calendar.
module Calendar (Days, Date (..), fromDate, toDate, toYear, fromYear) where

type Days = Double

data Date = Date { year :: Int, month :: Int, day :: Int, hour :: Double } deriving (Show, Eq)

fromDate :: Date -> Days
fromDate (Date y m d h) = fromIntegral (dayNumber y m d) - 0.5 + h / 24

-- | Days from 1 January 2000 to the start of a date.
dayNumber :: Int -> Int -> Int -> Int
dayNumber y m d = 365 * y' + y' `div` 4 + century + (153 * m' + 2) `div` 5 + d - 730426
  where
    a = if m <= 2 then 1 else 0
    y' = y - a                     -- the year and month in years that start in March
    m' = m + 12 * a - 3
    century | (y, m, d) >= (1582, 10, 15) = y' `div` 400 - y' `div` 100
            | otherwise = -2

toDate :: Days -> Date
toDate t = Date y m (n - dayNumber y m 1 + 1) (24 * (t + 0.5 - fromIntegral n))
  where
    n = floor (t + 0.5) :: Int
    guess = 2000 + floor (fromIntegral n / 365.25 :: Double) :: Int
    y = last [ c | c <- [guess - 1 .. guess + 1], dayNumber c 1 1 <= n ]
    m = last [ c | c <- [1 .. 12], monthStart c <= n ]
    monthStart c = dayNumber y c 1

-- | The date as a fractional year: 2004.0 is the start of 2004.
toYear :: Days -> Double
toYear t = fromIntegral y + (t - start y) / (start (y + 1) - start y)
  where y = year (toDate t)

fromYear :: Double -> Days
fromYear x = start y + (x - fromIntegral y) * (start (y + 1) - start y)
  where y = floor x

start :: Int -> Days
start y = fromDate (Date y 1 1 0)
