{-
Make an equation in which a sequence is displayed in the y coordinates of the indices at x.
So use FDM https://www.youtube.com/watch?v=scQ51q_1nhw
e.g. 2  0  2  6      0 1        0 2
d:    -2 2   4     -6 1       -1 2
        4  2    -10  7      -2  3
         -2  -12   17    -9   5
           -10  29    -26  14
              39  -55    40
                -94   95
                   189

f(x) = sum(k=0..inf) diff(k)(0) x(x-1)(x-k+1) /k!

f(x) = 2
    - 2x
    + 4(x(x-1))/2
    -2 (x(x-1)(x-2))/6
    -10 (x)(x-1)(x-2)(x-3)/24
    +39 (x)(x-1)(x-2)(x-3)(x-4)/120
    -94 (x)(x-1)(x-2)(x-3)(x-4)(x-5)/720 
    +189 (x)(x-1)(x-2)(x-3)(x-4)(x-5)(x-6)/5040

f(x) = 2
    - 2x
    + 2x(x-1)
    -(1/3)x(x-1)(x-2)
    -(10/24)x(x-1)(x-2)(x-3)
    +(39/120)x(x-1)(x-2)(x-3)(x-4)
    -(94/720)x(x-1)(x-2)(x-3)(x-4)(x-5) 
    +(189/5040)x(x-1)(x-2)(x-3)(x-4)(x-5)(x-6)

f(x) = 2
    - 2x
    +2x(x-1)
    -(1/3)x(x-1)(x-2)
    -(5/12)x(x-1)(x-2)(x-3)
    +(13/40)x(x-1)(x-2)(x-3)(x-4)
    -(47/360)x(x-1)(x-2)(x-3)(x-4)(x-5) 
    +(3/80)x(x-1)(x-2)(x-3)(x-4)(x-5)(x-6)

2-2x+2x(x-1)-(1/3)x(x-1)(x-2)-(5/12)x(x-1)(x-2)(x-3)+(13/40)x(x-1)(x-2)(x-3)(x-4)-(47/360)x(x-1)(x-2)(x-3)(x-4)(x-5)+(3/80)x(x-1)(x-2)(x-3)(x-4)(x-5)(x-6)

(3 x^7)/80 - (661 x^6)/720 + (2123 x^5)/240 - (6095 x^4)/144 + (6229 x^3)/60 - (5389 x^2)/45 + (483 x)/10 + 2

(27 x^7 - 661 x^6 + 6369 x^5 - 30475 x^4 + 74748 x^3 - 86224 x^2 + 34776 x + 1440)/720

Then create a polyominal graph based on the date with numbers and post it every day.

Calculate it and display it below and explain as text

hints: https://www.desmos.com/calculator/kwj1wgxlnw

-}

{-# OPTIONS_GHC -Wwarn #-}

module Main (main) where

import Data.Foldable
import Data.Time
import Data.Time.Calendar.MonthDay
import Data.Time.Calendar.OrdinalDate
import DatePoly
import Numeric.Natural
import Graphics.Rendering.Chart.Easy
import Graphics.Rendering.Chart.Backend.Cairo
import Polynomial
import Polynomial.Class
import Polynomial.Pretty
-- import Polynomial.NonEmpty

main :: IO ()
main = do
    now <- getCurrentTime
    let dateString = take 10 (show now)
    let d0 = dateToList now
    let initialDiffs' :: [Integer]
        initialDiffs' = initialDiffs d0

    let poly' :: Polynomial Rational
        poly' = polyFitting (fmap fromIntegral initialDiffs')
    let vals' :: [(Rational, Rational)]
        vals' = vals poly' [-1..8]
    putStrLn $ prettyPoly defaultPrettyPolyOptions $ poly'
    for_ vals' $ \(key, val) -> do
        putStrLn $ displayNum key <> ", " <> displayNum val

    -- we could do calculus or we could just do this...
    let polyG' :: Polynomial Double -- who needs Double?
        polyG' = polyFitting (fmap fromIntegral initialDiffs')
    let line' :: [(Double, Double)]
        line' = fmap (\val -> (val, evalPolyAt val polyG')) [-0.1, -0.09..7.1]

    let (minY, maxY) :: (Double, Double) = (fromIntegral @Integer $ round (minimum vals''), fromIntegral @Integer $ round (maximum vals'')) where
        vals'' = fmap snd line'

    -- Let's draw it!

    toFile (def & fo_size .~ (1920,1080)
                & fo_format .~ SVG 
            ) ("polynomial-" <> dateString <> ".svg") $ do
            layout_title .= ("Today's Polynomial for " <> dateString)
            layout_title_style . font_size .= 48
            layout_legend ?= (def & legend_label_style . font_size .~ 26)
            layout_x_axis . laxis_override .= (axis_grid .~ [-1..8]) -- . (axis_labels .~ [fmap (\n -> (n, show (round n))) [-10..10]])
            layout_y_axis . laxis_override .= (axis_grid .~ [minY..maxY]) -- . (axis_labels .~ [fmap (\n -> (n, show (round n))) [-10..10]])
            -- layout_y_axis . laxis_generate .= const (autoScaledAxis def (autoSteps 10 [1..10]))
            -- Cairo doesn't like Unicode extended apparently
                
            plot (fmap (\l -> l & plot_lines_style . line_width .~ 5) $
                line (prettyPoly defaultPrettyPolyOptions { displayXFn = displayXAscii } $ poly') [line'])
            plot (fmap (\p -> p & plot_points_style . point_radius .~ 10) $
                points (show d0) (zip [0..] (fromIntegral <$> d0)))