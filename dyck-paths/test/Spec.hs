module Spec (main) where

import Control.Monad (unless)
import Data.List (nub, sort)
import Dyck
import System.Exit (exitFailure)

main :: IO ()
main = do
  let ps = concatMap dyckPaths [0 .. 6]
      nonempty = drop 1 ps
      bad = filter (not . isDyck) (balancedWalks 4)
      distinct f = all (\n -> length (nub (map f (dyckPaths n))) == length (dyckPaths n)) [1 .. 5]
      narayana n k = binomial n k * binomial n (k - 1) `div` toInteger n
      count = toInteger . length
      checks =
        [ ("catalan", map catalan [0 .. 8] == [1, 1, 2, 5, 14, 42, 132, 429, 1430])
        , ("enumeration", all (\n -> count (dyckPaths n) == catalan n) [0 .. 8])
        , ("all valid", all isDyck ps)
        , ("words", all (\p -> fromWord (toWord p) == p) ps)
        , ("recurrence", all (\n -> catalan n == sum [ catalan k * catalan (n - 1 - k) | k <- [0 .. n - 1] ]) [1 .. 8])
        , ("narayana", and [ count [ p | p <- dyckPaths n, length (peaks p) == k ] == narayana n k | n <- [1 .. 6], k <- [1 .. n] ])
        , ("valleys", all (\p -> length (valleys p) == length (peaks p) - 1) nonempty)
        , ("example", let p = fromWord "UUDUUDDDUD" in
            (length (peaks p), height p, returns p, length (areaCells p)) == (3, 3, [8, 10], 4))
        , ("valley flip adds one cell", and [ canFlip i p && length (areaCells (flipAt i p)) == length (areaCells p) + 1
                                             | p <- ps, (i, _) <- valleys p ])
        , ("peak flips iff above 1", and [ canFlip i p == (h > 1) | p <- ps, (i, h) <- peaks p ])
        , ("grow and shrink", all (\p -> isDyck (grow p) && isDyck (shrink p) && semilength (shrink p) == semilength p - 1) nonempty)
        , ("first return", and [ U : a ++ D : b == p && isDyck a && isDyck b | p <- nonempty, Just (a, b) <- [firstReturn p] ])
        , ("matching", and [ sort (concat [ [i, j] | (i, j) <- matching p ]) == [0 .. length p - 1] | p <- nonempty ])
        , ("plane tree is a bijection", distinct planeTree)
        , ("binary tree is a bijection", distinct binTree)
        , ("triangulation is a bijection", distinct (sort . map snd . triangles))
        , ("triangle per pair", all (\p -> sort (map fst (triangles p)) == [0 .. semilength p - 1]) ps)
        , ("bad walks", (length (balancedWalks 4), length bad) == (70, 56))
        , ("reflection", all (\w -> last (heights (reflectTail w)) == -2 && reflectTail (reflectTail w) == w) bad
            && length (nub (map toWord (map reflectTail bad))) == 56)
        ]
  mapM_ (\(name, ok) -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ name)) checks
  unless (all snd checks) exitFailure
