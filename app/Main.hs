{-
# Kamisolve

Welcome, friend, to Kamisolve!

### What is Kami?
Kami and Kami 2 are puzzle games for mobile platforms. You are presented with a
board of colored tiles, with the goal to turn them all the same color in as few
moves as possible. It supports community content, and it has a thriving
userbase.

### What is Kamisolve?
This project aims to be two things:
- A program that solves Kami puzzles. You can use this to help solve a
  difficult puzzle, or to check a solved puzzle for a better solution.
- An in-depth walkthrough/tutorial of how one might go about creating something
  like this.

Kamisolve is an example of Literate Programming: The source file is designed to
compile to both machine-readable bytecode, and also to this human-readable
document.

## Capabilities

Before writing any code, we need a clear idea of what we need it to do.

We'll start with the rules of Kami:
- The board is a 10x29 isometric grid of triangular tiles
- Each tile can be empty, or one of five colors
- The colors differ depending on which pallete was chosen by the board's author
- The free default pallete is red, orange, yellow, green, blue
- A color is selected, and then used to bucket-fill an area of another color
- Any adjacent fields of the new color will join into one
- The goal is to turn every tile the same color
- The number in the bottom left is the number of turns until par
- If par is exceeded, the game is lost and must be reset

My hope with this project is to present a case study of ... myself, I guess.
This is a project that fascinates me, and I want to showcase a variety of
clever optimization techniques I've discovered, and see them work for myself.
I hope to do this in a way that's easy to follow, and supported by data.

I've wanted to write something like this for a long time, mostly for practice,
but also just for the love of the craft. As a professional developer, I've
never been given the time or permission to write my code and docs to my
personal (admittedly idealistic) self-standards.

First of all, let's get the imports out of the way:
-}

module Main (main) where

import Data.Maybe
import Data.List (sortBy, sort, groupBy, group, partition, insert, mapAccumL, tails)
import Data.Function (on)
import Data.Char
import Data.Tuple

--import Vision.Image as I

{-
## Data Types
When writing any nontrivial code, the first step is _always_ to design some strong
data types. Having a good handle on what your data looks like, and how your code will
need to interact with it, will go a very long way toward keeping things consistent
and maintainable.

In Kami, the data to be represented is as such:
- An isometric grid, containing 10 columns of 29 triangular tiles each, 290 tiles total
- Each tile can be one of five colors or patterns, depending on the puzzle's color palette
- Tiles can also be empty/missing

The first thing we need to define is the set of usable colors. I've named them `R` (red),
`O` (orange), `Y` (yellow), `G` (green), and `B` (blue), because these are the colors in
the default pallette. `N` (none) should be used if the tile is missing.

The board itself can readily be represented as `[[Color]]`: a two-dimensional matrix of
colors, one for each of the 290 tiles. This is not an ideal approach, as we'll discover
later. But for now, it's good enough.
-}

data Color = N | R | O | Y | G | B
    deriving (Eq, Ord, Enum, Bounded, Read, Show)

data ColorNode = ColorNode
    { nidx :: Int
    , nclr :: Color
    , ntil :: [Strip]
    } deriving (Eq, Ord, Read, Show)

data ColorGraph = ColorGraph
    { nodes :: [ColorNode]
    , edges :: [(Int, Int)]
    } deriving (Eq, Ord, Read, Show)

data ColorId = ColorId
    { idx :: Int
    , xid :: Int
    , yid :: Int
    , clr :: Color
    } deriving (Eq, Ord, Read, Show)

data Strip = Strip
    { sidx :: (Int, Int)
    , sxid :: Int
    , syid :: (Int, Int)
    , snod :: Int
    , sclr :: Color
    } deriving (Eq, Ord, Read, Show)

type Column = [Strip]

-- Interpret the board from a screenshot

-- Preprocess a screenshot to make it easier to read
--preprocess :: (Image i) => i -> i

-- Align a grid to the image, return an accurate matrix
--matchgrid :: (Image i) => i -> expectedmatrix -> err

-- Given a set of points, isolate the boundary shape and average its colors
--isolate :: (Image i) => i -> [(Int, Int)] -> Color

-- Extract a board from a screenshot
--readboard :: (Image i) => i -> [Color]

-- Teaching the computer how to play

{-
Now that the computer can represent the game board in-memory, we need to teach it how to
actually play. At minimum, this means:
- A function that colors an area
- A function that checks if the game is over
-}

-- Check if the game is over
gameover :: ColorGraph -> Bool
gameover (ColorGraph (x:xs) _) = all (((==) `on` nclr) x) xs
gameover _ = False

-- Given a state and a move, return the resulting state
child :: (Int, Color) -> ColorGraph -> ColorGraph
child p@(idx, clr) (ColorGraph xs vs) = ColorGraph nxs nvs
    where
        nbs = [nidx n | (a, b) <- vs ++ map swap vs, idx == a, n <- xs, clr == nclr n, nidx n == b]
        nxs = filter (flip notElem nbs.nidx) $ map stc xs
        nvs = filter (uncurry (/=)) . snub . map (swp.mrg) $ vs
        swp (a, b) = if a > b then (b, a) else (a, b)
        mrg (a, b) = (mrg' a, mrg' b)
        mrg' n = if n `elem` nbs then idx else n
        stc y = if idx == nidx y then y {nidx = idx, nclr = clr} else y

-- List the results of all possible moves from this state
children :: ColorGraph -> [ColorGraph]
children cg@(ColorGraph xs _) = [child (nidx n, d) cg | n <- xs, d <- [R ..B], nclr n /= d]

-- Useful data about the board

-- Generate a canon hash for the given board
--hashboard :: ColorGraph -> Int

-- Estimate the number of moves needed to win (can't be more than the real number)
--heuristic :: ColorGraph -> Int

-- Speed up execution by caching results

-- Retrieve a cached score for this board from the db
--checktable :: Int -> IO Maybe Int

-- Add a new hash/score pair to the db
--cachetable :: Int -> Int -> IO ()

-- Search for the best score

-- The A* algorithm, which is perfect for finding the lowest scores
--astar :: Int -> ColorGraph -> Maybe Int

-- A simpler algorithm, we can't use A* until we've developed a useable heuristic
search :: Int -> Int -> ColorGraph -> Maybe Int
search depth deepest cg
    | depth >= deepest = Nothing
    | gameover cg = Just depth
    | otherwise = listToMaybe . sort . mapMaybe (search (depth + 1) deepest) $ children cg

-- Pulling everything together

{-
At this point, we need to rethink the way tilemaps are converted to color graphs.
This time, we will simplify the graph as part of the conversion, rather than after
it: this should massively reduce the amount of work necessary to find the answer.

We'll try a _Divide and Conquer_ approach: we can build a color strip for each column,
and then stitch the columns together.
-}

--buildgraph :: [(Int, Color)] -> [[Color]] -> ColorGraph
--        nxid = (max $ map nidx $ nodes cg) + 1

buildcol :: [ColorId] -> Column
buildcol xs = map buildstrip $ groupBy f xs
    where f xc yc = clr xc == clr yc

buildstrip :: [ColorId] -> Strip
buildstrip xs@(x:_) = Strip (idx x, idx y) (xid x) (yid x, yid y) (-1) (clr x)
    where y = last xs

-- data ColorNode = ColorNode
--     { nidx :: Int
--     , nclr :: Color
--     , ntil :: [Strip]
--     } deriving (Eq, Ord, Read, Show)

-- data ColorGraph = ColorGraph
--     { nodes :: [ColorNode]
--     , edges :: [(Int, Int)]
--     } deriving (Eq, Ord, Read, Show)

-- data Strip = Strip
--     { sidx :: (Int, Int)
--     , sxid :: Int
--     , syid :: (Int, Int)
--     , snod :: Int
--     , sclr :: Color
--     } deriving (Eq, Ord, Read, Show)

-- functions I'll need:
-- - check for contact
-- - link to a node
-- - merge into a node
-- - create a new node
-- - insert the new node
-- look at the top strip in each column:
-- - if the strips touch and are the same color:
--   - add the left strip's snod to that of the right strip
--   - add the right strip to the ntil list on the left strip's snod
-- - if the above is true, but the right strip already has an snod
--   - combine the nodes into one
-- - otherwise:
--   - create a new snod for the strip
--   - create a matching node and put it in the graph
stitch :: (Int, Column, ColorGraph) -> Column -> (Int, Column, ColorGraph)
stitch (nidx', ts, cg') is' = (nidx, is, cg)
    where
        cg = foldl' mergenodes (ColorGraph nds egs) ns
        nds = nodes cg' ++ nds'
        egs = edges cg' ++ ds ++ es
        -- nds': new nodes created with this column
        nds' = map cvt $ groupBy ((==) `on` snod) nds''
        nds'' = sortBy (compare `on` snod) [i | i <- is, snod i >= nidx']
        cvt xs@(x:_) = ColorNode (snod x) (sclr x) xs
        -- ds: pairs of incoming strips sharing a diagonal edge
        ds = mapMaybe mp $ tails is
        mp (x:y:_) | conn x y = Just (snod x, snod y)
        mp _ = Nothing
        conn x y = snd (syid x) + 1 == fst (syid y)
        -- nidx: next available free index
        -- ns: sets of nodes to merge
        -- es: pairs of nodes sharing a vertical edge
        -- is: processed incoming column
        ((nidx, ns, es), is) = mapAccumL (tag ts) (nidx', [], []) is'

-- Fix a color graph by merging the given nodes together
mergenodes :: ColorGraph -> [Int] -> ColorGraph
mergenodes cg [] = cg
mergenodes cg xs@(x:_) = ColorGraph (insert c ds) es
    where
        c = x { ntil = concatMap ntil cs }
        (cs, ds) = partition (flip elem xs.snod) $ nodes cg
        es = normedge . map f $ edges cg
        f (j, k) = (f' j, f' k)
        f' n = if n `elem` xs then x else n

-- Repeatedly normalize until no change
normnode :: [[Int]] -> [[Int]]
normnode ns
    | ns == ns' = ns
    | otherwise = normnode ns'
    where ns' = normnode' ns

-- Normalize a list of node merges
-- - filter out any empty fields
-- - merge node fields that have any nodes in common
normnode' :: [[Int]] -> [[Int]]
normnode' [] = []
normnode' ([]:ns) = normnode ns
normnode' (n:ns) = snub (concat (n:cs)) : normnode ds
    where (cs, ds) = partition (overlap n) ns

overlap :: [Int] -> [Int] -> Bool
overlap (x:xs) (y:ys)
    | x == y = True
    | x < y = overlap xs (y:ys)
    | x > y = overlap (x:xs) ys
overlap _ _ = False

-- sort and deduplicate
snub :: (Eq a) => [a] -> [a]
snub xs = map head $ group $ sort xs

-- Normalize a list of edges:
-- - ensure the smaller value comes first in each pair
-- - then sort all pairs, delete any duplicates, delete any loops
normedge :: [(Int, Int)] -> [(Int, Int)]
normedge es = filter (uncurry (/=)) . snub $ map swp es
    where swp (a, b) = if a > b then (b, a) else (a, b)

type TagTrip = (Int, [[Int]], [(Int, Int)])

-- Add a node tag to an incoming strip
tag :: Column -> TagTrip -> Strip -> (TagTrip, Strip)
tag ts (nidx', ons, oes) i' = ((nidx, ns:ons, es ++ oes), i)
    where
        (nidx, i, ns) = tag' nidx' i' ns'
        es = [(snod i, e) | e <- es']
        (ns', es') = seam ts i

tag' :: Int -> Strip -> [Int] -> (Int, Strip, [Int])
tag' nidx i [] = (nidx + 1, i {snod = nidx}, [])
tag' nidx i xs = (nidx, i {snod = head xs}, snub xs)

-- This function exists to examine one new strip and decide its fate,
-- based only on how it interacts with the strips to its left.
-- The results include:
-- - which nodes the strip belongs to
-- - any new edges to add
seam :: Column -> Strip -> ([Int], [Int])
seam [] _ = ([], [])
seam (c:cs) d
    | contact c d = conn $ seam cs d
    | fst (syid c) > fst (syid d) = ([], [])
    | otherwise = seam cs d
    where
        conn (ns, es)
            | sclr c == sclr d = (snod c:ns, es)
            | otherwise = (ns, snod c:es)

-- contact:
--   same color: join nodes
--   different colors: edge nodes
--   left descends lower
--   right descends lower
-- no contact
--   left descends lower
--   right descends lower

contact :: Strip -> Strip -> Bool
contact x y 
    | df == di = odd (sxid y) == odd di
    | otherwise = df > di
    where
        di = max (fst $ syid x) (fst $ syid y)
        df = min (snd $ syid x) (snd $ syid y)

buildedge :: (ColorId, ColorId, ColorId) -> [(Int, Int)]
buildedge (x, y, z) = catMaybes [edgedown x y, edgeright x z]

edgedown :: ColorId -> ColorId -> Maybe (Int, Int)
edgedown (ColorId xi xu xv xc) (ColorId yi yu yv yc)
    | xc == N || yc == N = Nothing
    | xu + 1 /= yu || xv /= yv = Nothing
    | otherwise = Just (xi, yi)

edgeright :: ColorId -> ColorId -> Maybe (Int, Int)
edgeright (ColorId xi xu xv xc) (ColorId zi zu zv zc)
    | xc == N || zc == N = Nothing
    | xu /= zu || xv + 1 /= zv = Nothing
    | odd xu == odd xv = Nothing
    | otherwise = Just (xi, zi)

indexmap :: [[Color]] -> [[ColorId]]
indexmap cs = zipWith (\id col -> zipWith (f id) [0..] col) [0..] cs
    where
        f u v = ColorId (g u v) u v
        g u v = u*h + v
        h = length $ head cs

-- fmain :: String -> String
-- fmain x = show . search 0 5 $ foldl' (flip child) (ColorGraph nodes edges) nodes
--     where
--         nodes = mknodes [(0, Y), (1, B), (2, G), (3, R), (4, R), (5, O), (6, O), (7, O), (8, O), (9, O), (10, O), (11, O)]
--         edges = [(0, 1), (1, 2), (2, 3), (2, 4), (2, 5), (2, 6), (3, 7), (4, 5), (4, 6), (4, 7), (4, 8), (4, 9), (4, 10), (4, 11)]
--         mknodes xs = map (\(i, c) -> ColorNode i c []) xs

-- stitch :: (Int, Column, ColorGraph) -> Column -> (Int, Column, ColorGraph)
-- buildcol :: [ColorId] -> Column
-- indexmap :: Int -> Int -> Int -> [[Color]] -> [ColorId]
fmain :: String -> String
fmain x = show . search 0 5 . third $ foldl' stitch initi columns
    where
        wd = maximum $ map length preproc
        preproc = map (map (read.(:[]).toUpper).filter isAlpha) $ lines x
        colormap = indexmap $ map (take wd.(++ repeat N)) preproc
        columns = map buildcol colormap
        -- nodes = [(i, c) | (ColorId i _ _ c) <- colormap, c /= N]
        -- edges = concatMap buildedge $ zip3 colormap (offset 1 colormap) (offset wd colormap)
        -- offset n o = drop n $ o ++ repeat (ColorId 0 0 0 N)
        initi = (0, [], ColorGraph [] [])
        third (_, _, x) = x

main :: IO ()
main = interact fmain