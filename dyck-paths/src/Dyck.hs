-- | Dyck paths, their statistics, and their bijections with other Catalan objects.
module Dyck
  ( Step (..), Path, semilength, isDyck, heights, dyckPaths, fromWord, toWord
    -- * Local moves
  , Turn (..), turns, flipAt, canFlip, grow, shrink
    -- * Statistics
  , peaks, valleys, returns, height, areaCells
    -- * Counting
  , catalan, binomial, balancedWalks
    -- * First-return decomposition
  , firstReturn
    -- * Bijections
  , matching, Plane (..), planeTree, Bin (..), binTree, triangles
    -- * Reflection
  , firstBelow, reflectTail
  ) where

data Step = U | D deriving (Show, Eq)

type Path = [Step]

semilength :: Path -> Int
semilength p = length p `div` 2

-- | Height at each of the points 0 .. length p.
heights :: Path -> [Int]
heights = scanl (\h s -> if s == U then h + 1 else h - 1) 0

isDyck :: Path -> Bool
isDyck p = all (>= 0) hs && last hs == 0
  where hs = heights p

fromWord :: String -> Path
fromWord = map (\c -> if c == 'U' then U else D)

toWord :: Path -> String
toWord = concatMap show

-- | All Dyck paths with n up steps.
dyckPaths :: Int -> [Path]
dyckPaths n = go n 0
  where
    go :: Int -> Int -> [Path]
    go 0 h = [replicate h D]
    go u h = map (U :) (go (u - 1) (h + 1)) ++ (if h > 0 then map (D :) (go u (h - 1)) else [])

-- | A corner of the path.
data Turn = Peak | Valley deriving (Show, Eq)

-- | All corners as (position, height, kind).
turns :: Path -> [(Int, Int, Turn)]
turns p = [ (i, h, if a == U then Peak else Valley)
          | (i, h, a, b) <- zip4' [1 ..] (drop 1 (heights p)) p (drop 1 p), a /= b ]
  where
    zip4' (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []

-- | Swap the steps on both sides of point i, turning a peak into a valley or back.
flipAt :: Int -> Path -> Path
flipAt i p = case splitAt (i - 1) p of
  (before, a : b : after) -> before ++ b : a : after
  _ -> p

canFlip :: Int -> Path -> Bool
canFlip i = isDyck . flipAt i

-- | One more pair, as a new hill at the end.
grow :: Path -> Path
grow p = p ++ [U, D]

-- | Remove the last peak.
shrink :: Path -> Path
shrink p = case [ i | (i, _, Peak) <- turns p ] of
  [] -> p
  is -> take (last is - 1) p ++ drop (last is + 1) p

peaks, valleys :: Path -> [(Int, Int)]
peaks p = [ (i, h) | (i, h, Peak) <- turns p ]
valleys p = [ (i, h) | (i, h, Valley) <- turns p ]

-- | Positions after the start where the path touches the ground.
returns :: Path -> [Int]
returns p = [ i | (i, 0) <- drop 1 (zip [0 ..] (heights p)) ]

height :: Path -> Int
height = maximum . heights

-- | Centres of the unit diamonds between the path and the lowest zigzag.
areaCells :: Path -> [(Int, Int)]
areaCells p = [ (x, y) | (x, h) <- zip [0 ..] (heights p), y <- [h - 1, h - 3 .. 1] ]

binomial :: Int -> Int -> Integer
binomial n k
  | k < 0 || k > n = 0
  | otherwise = foldl (\acc i -> acc * toInteger (n - k + i) `div` toInteger i) 1 [1 .. k]

catalan :: Int -> Integer
catalan n = binomial (2 * n) n `div` toInteger (n + 1)

-- | All walks with n up and n down steps, whether or not they go below ground.
balancedWalks :: Int -> [Path]
balancedWalks n = go n n
  where
    go :: Int -> Int -> [Path]
    go 0 d = [replicate d D]
    go u 0 = [replicate u U]
    go u d = map (U :) (go (u - 1) d) ++ map (D :) (go u (d - 1))

-- | Write a nonempty path as U a D b, where D is the first return to the ground.
firstReturn :: Path -> Maybe (Path, Path)
firstReturn p = case returns p of
  r : _ -> Just (take (r - 2) (drop 1 p), drop r p)
  [] -> Nothing

-- | Each up step with its matching down step (step indices from 0), ordered by up step.
-- The position in this list is the number of the pair in all the bijections.
matching :: Path -> [(Int, Int)]
matching p = [ (i, close i) | (i, U) <- zip [0 ..] p ]
  where
    hs = heights p
    close i = head [ j | (j, h) <- drop (i + 1) (zip [0 ..] (drop 1 hs)), h == hs !! i ]

-- | An ordered tree node: pair number and children.
data Plane = Plane Int [Plane] deriving (Show, Eq)

-- | The children of the root of the ordered tree of a path.
planeTree :: Path -> [Plane]
planeTree = go 0
  where
    go k p = case firstReturn p of
      Nothing -> []
      Just (a, b) -> Plane k (go (k + 1) a) : go (k + 1 + semilength a) b

data Bin = Leaf | Bin Int Bin Bin deriving (Show, Eq)

-- | U a D b becomes a node with a on the left and b on the right.
binTree :: Path -> Bin
binTree = go 0
  where
    go k p = case firstReturn p of
      Nothing -> Leaf
      Just (a, b) -> Bin k (go (k + 1) a) (go (k + 1 + semilength a) b)

-- | Triangulation of the polygon with vertices 0 .. n+1: for each pair its
-- triangle.  The root of the binary tree sits on the edge from 0 to n+1.
triangles :: Path -> [(Int, (Int, Int, Int))]
triangles p = go 0 (semilength p + 1) (binTree p)
  where
    go _ _ Leaf = []
    go i j (Bin k l r) = (k, (i, m, j)) : go i m l ++ go m j r
      where m = i + size l + 1
    size Leaf = 0
    size (Bin _ l r) = 1 + size l + size r :: Int

-- | The first point where a walk is at height -1.
firstBelow :: Path -> Maybe Int
firstBelow p = case [ i | (i, -1) <- zip [0 ..] (heights p) ] of
  i : _ -> Just i
  [] -> Nothing

-- | Swap up and down in everything after the first visit to height -1.
reflectTail :: Path -> Path
reflectTail p = case firstBelow p of
  Nothing -> p
  Just i -> take i p ++ map (\s -> if s == U then D else U) (drop i p)
