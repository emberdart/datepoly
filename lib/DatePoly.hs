{-# OPTIONS_GHC -Wwarn #-}

module DatePoly where

import Data.Time
import Data.Time.Calendar.MonthDay
import Data.Time.Calendar.OrdinalDate
import Numeric.Natural
import Polynomial
import Polynomial.Class

-- Date stuff
dateToList :: Num a => UTCTime -> [a]
dateToList utcTime = [
    fromIntegral millennium,
    fromIntegral century,
    fromIntegral decade,
    fromIntegral yearunits,
    fromIntegral monthtens,
    fromIntegral monthunits,
    fromIntegral daytens,
    fromIntegral dayunits
    ] where
        (year, dayOfYear) = toOrdinalDate . utctDay $ utcTime
        (month, day) = dayOfYearToMonthAndDay (isLeapYear year) dayOfYear
        (millennium, centyears) = divMod year 1000
        (century, decyears) = divMod centyears 100
        (decade, yearunits) = divMod decyears 10
        (monthtens, monthunits) = divMod month 10
        (daytens, dayunits) = divMod day 10

diff :: Num a => [a] -> [a]
diff xs = zipWith (-) (drop 1 xs) xs

fntimes :: Natural -> (a -> a) -> a -> a
fntimes 0 _ val = val
fntimes 1 f val = f val
fntimes n f val = f (fntimes (n - 1) f val)

initialDiffs :: Num a => [a] -> [a]
initialDiffs d0 = fmap (\s -> s !! 0) $ fmap (\n -> fntimes n diff d0) [0..(fromIntegral (length d0) - 1)]

fac :: (Num a, Enum a) => a -> a
fac n = product [1..n]

invfac :: (Integral a, Fractional b, Enum b) => a -> Polynomial b
invfac n = fromNumList [1 / fac (fromIntegral n)]

fallingFactorialX :: (Integral a, Fractional b) => a -> Polynomial b
fallingFactorialX 0 = 1
fallingFactorialX 1 = x
fallingFactorialX n = (x - (fromInteger (fromIntegral n)) + 1) * fallingFactorialX (n - 1)

-- 3/80x⁷ - 661/720x⁶ + 2123/240x⁵ - 6095/144x⁴ + 6229/60x³ - 5389/45x² + 483/10x + 2 ?
-- (191/5040)𝑥⁷ - (667/720)𝑥⁶ + (6419/720)𝑥⁵ - (6137/144)𝑥⁴ + (18803/180)𝑥³ - (10841/90)𝑥² + (3401/70)𝑥 + 2
polyFitting :: (Enum a, Fractional a) => [a] -> Polynomial a
polyFitting initialDiffs' = sum $ fmap (\(i, val) -> fromNumList [val] * fallingFactorialX @Integer i * invfac i) $ zip [0..] initialDiffs'

vals :: (EvalPoly p a) => p a -> [a] -> [(a, a)]
vals poly' xs = fmap (\val -> (val, evalPolyAt val poly')) xs

-- nrStep :: (Enum a, Fractional a) => Polynomial a -> a -> a
-- nrStep poly' guess = guess - (evalPolyAt guess poly' / evalPolyAt guess (differentiate poly'))