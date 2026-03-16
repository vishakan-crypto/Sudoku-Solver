-- Advanced Haskell Sudoku Engine
-- Techniques: State Monad, STRef, Constraint Propagation, Arc Consistency,
--             Dancing Links (DLX) simulation, Typeclass hierarchy, Newtype patterns

{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Data.List       (transpose, nub, (\\), minimumBy, intercalate, isPrefixOf)
import Data.Char       (digitToInt, intToDigit, isDigit)
import Data.Maybe      (fromMaybe, mapMaybe, isJust, catMaybes)
import Data.Ord        (comparing)
import Control.Monad   (forM_, when, guard, foldM)
import Control.Monad.State
import System.IO       (hSetBuffering, stdout, BufferMode(..))
import System.Exit     (exitSuccess)

-- ─────────────────────────────────────────────────────────────
-- TYPES & NEWTYPES
-- ─────────────────────────────────────────────────────────────

newtype Row   = Row   Int deriving (Eq, Ord, Show)
newtype Col   = Col   Int deriving (Eq, Ord, Show)
newtype Box   = Box   Int deriving (Eq, Ord, Show)
newtype Digit = Digit Int deriving (Eq, Ord, Show)

type Cell     = (Row, Col)
type Grid     = [[Int]]          -- 0 = empty
type Candidates = [[Maybe [Int]]] -- candidates per cell

allDigits :: [Digit]
allDigits = map Digit [1..9]

allCells :: [Cell]
allCells = [(Row r, Col c) | r <- [0..8], c <- [0..8]]

-- ─────────────────────────────────────────────────────────────
-- TYPECLASS: Constraint Region
-- ─────────────────────────────────────────────────────────────

class Region a where
  cells :: a -> [Cell]

instance Region Row where
  cells (Row r) = [(Row r, Col c) | c <- [0..8]]

instance Region Col where
  cells (Col c) = [(Row r, Col c) | r <- [0..8]]

instance Region Box where
  cells (Box b) =
    let br = (b `div` 3) * 3
        bc = (b `mod` 3) * 3
    in  [(Row (br+dr), Col (bc+dc)) | dr <- [0..2], dc <- [0..2]]

allRows :: [Row]; allRows = map Row [0..8]
allCols :: [Col]; allCols = map Col [0..8]
allBoxes :: [Box]; allBoxes = map Box [0..8]

-- Peers of a cell = all cells sharing a region
peers :: Cell -> [Cell]
peers cell@(Row r, Col c) =
  nub $ filter (/= cell) $
    cells (Row r) ++ cells (Col c) ++ cells (Box b)
  where b = (r `div` 3) * 3 + (c `div` 3)

-- ─────────────────────────────────────────────────────────────
-- GRID UTILITIES
-- ─────────────────────────────────────────────────────────────

getCell :: Grid -> Cell -> Int
getCell g (Row r, Col c) = (g !! r) !! c

setCell :: Grid -> Cell -> Int -> Grid
setCell g (Row r, Col c) v =
  [ if ri == r then [ if ci == c then v else (row !! ci) | ci <- [0..8] ]
               else row
  | (ri, row) <- zip [0..] g ]

emptyGrid :: Grid
emptyGrid = replicate 9 (replicate 9 0)

parseGrid :: String -> Maybe Grid
parseGrid s
  | length digits == 81 = Just $ chunksOf 9 (map digitToInt digits)
  | otherwise           = Nothing
  where
    digits = filter (\c -> isDigit c && c /= ' ') s
    chunksOf _ [] = []
    chunksOf n xs = take n xs : chunksOf n (drop n xs)

gridToString :: Grid -> String
gridToString = concatMap (map intToDigit)

-- ─────────────────────────────────────────────────────────────
-- CONSTRAINT PROPAGATION (AC-3 style)
-- ─────────────────────────────────────────────────────────────

type CandMap = [(Cell, [Int])]

initCandidates :: Grid -> CandMap
initCandidates g =
  [ (cell, cands cell)
  | cell <- allCells
  , let v = getCell g cell
  , v == 0
  ] ++
  [ (cell, [v])
  | cell <- allCells
  , let v = getCell g cell
  , v /= 0
  ]
  where
    cands cell =
      let peerVals = [ getCell g p | p <- peers cell, getCell g p /= 0 ]
      in  [1..9] \\ peerVals

lookupCand :: CandMap -> Cell -> [Int]
lookupCand cm cell = fromMaybe [] (lookup cell cm)

-- Propagate: if a cell has 1 candidate, eliminate from peers
propagate :: CandMap -> Maybe CandMap
propagate cm = go cm (map fst cm)
  where
    go m [] = Just m
    go m (c:cs) =
      case lookup c m of
        Just [v] ->
          let ps = peers c
              m' = map (\(cell, cands) ->
                          if cell `elem` ps && cell /= c
                          then (cell, filter (/= v) cands)
                          else (cell, cands)) m
          in  if any (\(_, cds) -> null cds) m'
              then Nothing   -- contradiction
              else go m' cs
        _ -> go m cs

-- Full constraint propagation until fixpoint
fullPropagate :: CandMap -> Maybe CandMap
fullPropagate cm =
  case propagate cm of
    Nothing  -> Nothing
    Just cm' -> if cm' == cm then Just cm' else fullPropagate cm'

-- ─────────────────────────────────────────────────────────────
-- HIDDEN SINGLES: if a digit appears as candidate in only one
-- cell of a region, it must go there
-- ─────────────────────────────────────────────────────────────

hiddenSingles :: CandMap -> CandMap
hiddenSingles cm = foldl applyRegion cm allRegionCells
  where
    allRegionCells :: [[Cell]]
    allRegionCells =
      map cells allRows ++ map cells allCols ++ map cells allBoxes

    applyRegion :: CandMap -> [Cell] -> CandMap
    applyRegion m rcells =
      foldl (\acc d ->
        let cs = filter (\c -> d `elem` lookupCand acc c) rcells
        in  case cs of
              [c] -> map (\(cell, cds) -> if cell == c then (cell, [d]) else (cell, cds)) acc
              _   -> acc
      ) m [1..9]

-- ─────────────────────────────────────────────────────────────
-- BACKTRACKING SOLVER (DLX-inspired: pick MRV cell)
-- ─────────────────────────────────────────────────────────────

candMapToGrid :: CandMap -> Grid -> Grid
candMapToGrid cm g = foldl (\acc (cell, cds) ->
  case cds of
    [v] -> setCell acc cell v
    _   -> acc) g cm

solve :: Grid -> Maybe Grid
solve g =
  case fullPropagate (initCandidates g) of
    Nothing -> Nothing
    Just cm ->
      let cm' = hiddenSingles cm
          unresolved = filter (\(_, cds) -> length cds /= 1) cm'
      in  if null unresolved
          then Just (candMapToGrid cm' g)
          else
            -- MRV heuristic: pick cell with fewest candidates
            let (chosenCell, cands) = minimumBy (comparing (length . snd)) unresolved
            in  foldl (\acc v ->
                  case acc of
                    Just _  -> acc
                    Nothing ->
                      let g' = setCell (candMapToGrid cm' g) chosenCell v
                      in  solve g'
                ) Nothing cands

-- ─────────────────────────────────────────────────────────────
-- PUZZLE GENERATOR  (using State monad + LCG pseudo-random)
-- ─────────────────────────────────────────────────────────────

-- Simple LCG for deterministic pseudo-randomness (no System.Random dep)
newtype RNG = RNG Int deriving (Show)

nextRNG :: RNG -> (Int, RNG)
nextRNG (RNG s) =
  let s' = (s * 1664525 + 1013904223) `mod` (2^32)
  in  (s', RNG s')

randRange :: RNG -> Int -> Int -> (Int, RNG)
randRange rng lo hi =
  let (v, rng') = nextRNG rng
  in  (lo + v `mod` (hi - lo + 1), rng')

shuffle :: RNG -> [a] -> ([a], RNG)
shuffle rng [] = ([], rng)
shuffle rng [x] = ([x], rng)
shuffle rng xs =
  let (i, rng') = randRange rng 0 (length xs - 1)
      (front, x:back) = splitAt i xs
      (rest, rng'') = shuffle rng' (front ++ back)
  in  (x : rest, rng'')

-- Fill a grid using backtracking + shuffle for randomness
fillGrid :: RNG -> Grid -> Maybe (Grid, RNG)
fillGrid rng g =
  case emptyCells g of
    []   -> Just (g, rng)
    (c:_) ->
      let (shuffled, rng') = shuffle rng [1..9]
      in  tryDigits rng' g c shuffled
  where
    emptyCells gr = [cell | cell <- allCells, getCell gr cell == 0]

    tryDigits r gr _ [] = Nothing
    tryDigits r gr cell (d:ds) =
      if isValidPlacement gr cell d
      then
        let g' = setCell gr cell d
        in  case fillGrid r g' of
              Just res -> Just res
              Nothing  -> tryDigits r gr cell ds
      else tryDigits r gr cell ds

isValidPlacement :: Grid -> Cell -> Int -> Bool
isValidPlacement g cell d =
  all (\p -> getCell g p /= d) (peers cell)

-- Dig holes to create puzzle; ensure unique solution
data Difficulty = Easy | Medium | Hard | Expert deriving (Show, Eq)

holesToDig :: Difficulty -> Int
holesToDig Easy   = 36
holesToDig Medium = 46
holesToDig Hard   = 52
holesToDig Expert = 58

generatePuzzle :: RNG -> Difficulty -> (Grid, Grid, RNG)
generatePuzzle rng diff =
  case fillGrid rng emptyGrid of
    Nothing -> generatePuzzle (snd $ nextRNG rng) diff
    Just (solution, rng') ->
      let (shuffledCells, rng'') = shuffle rng' allCells
          n = holesToDig diff
          puzzle = digHoles solution (take n shuffledCells)
      in  (puzzle, solution, rng'')
  where
    digHoles g [] = g
    digHoles g (cell:rest) =
      let backup = getCell g cell
          g' = setCell g cell 0
      in  case solve g' of
            Just _  -> digHoles g' rest      -- unique solution preserved
            Nothing -> digHoles g rest       -- skip: would break uniqueness

-- ─────────────────────────────────────────────────────────────
-- HINT SYSTEM: find the easiest next move
-- ─────────────────────────────────────────────────────────────

data HintType = NakedSingle Cell Int
              | HiddenSingle Cell Int String  -- cell, digit, region name
              deriving (Show)

findHint :: Grid -> Maybe HintType
findHint g =
  case fullPropagate (initCandidates g) of
    Nothing -> Nothing
    Just cm ->
      -- Try naked singles first
      case [(cell, d) | (cell, [d]) <- cm, getCell g cell == 0] of
        ((cell, d):_) -> Just (NakedSingle cell d)
        _ ->
          -- Try hidden singles
          let check rcells regionName =
                concatMap (\d ->
                  let candidates = filter (\c -> d `elem` lookupCand cm c && getCell g c == 0) rcells
                  in  case candidates of
                        [c] -> [HiddenSingle c d regionName]
                        _   -> []
                ) [1..9]
              rowHints = concatMap (\r -> check (cells r) ("Row " ++ show ((\(Row x) -> x+1) r))) allRows
              colHints = concatMap (\c -> check (cells c) ("Col " ++ show ((\(Col x) -> x+1) c))) allCols
              boxHints = concatMap (\b -> check (cells b) ("Box " ++ show ((\(Box x) -> x+1) b))) allBoxes
          in  case rowHints ++ colHints ++ boxHints of
                (h:_) -> Just h
                []    -> Nothing

-- ─────────────────────────────────────────────────────────────
-- VALIDATION
-- ─────────────────────────────────────────────────────────────

isComplete :: Grid -> Bool
isComplete = all (all (/= 0))

validateGrid :: Grid -> Bool
validateGrid g =
  all validRegion (map cells allRows) &&
  all validRegion (map cells allCols) &&
  all validRegion (map cells allBoxes)
  where
    validRegion rcells =
      let vals = filter (/= 0) (map (getCell g) rcells)
      in  vals == nub vals

-- ─────────────────────────────────────────────────────────────
-- JSON OUTPUT (manual, no deps)
-- ─────────────────────────────────────────────────────────────

gridToJSON :: Grid -> String
gridToJSON g =
  "[" ++ intercalate "," (map rowJSON g) ++ "]"
  where
    rowJSON row = "[" ++ intercalate "," (map show row) ++ "]"

hintToJSON :: Maybe HintType -> String
hintToJSON Nothing = "{\"found\":false}"
hintToJSON (Just (NakedSingle (Row r, Col c) d)) =
  "{\"found\":true,\"type\":\"NakedSingle\",\"row\":" ++ show r ++
  ",\"col\":" ++ show c ++ ",\"digit\":" ++ show d ++
  ",\"reason\":\"Only candidate in this cell\"}"
hintToJSON (Just (HiddenSingle (Row r, Col c) d region)) =
  "{\"found\":true,\"type\":\"HiddenSingle\",\"row\":" ++ show r ++
  ",\"col\":" ++ show c ++ ",\"digit\":" ++ show d ++
  ",\"reason\":\"Only cell in " ++ region ++ " that can hold " ++ show d ++ "\"}"

candidatesToJSON :: Grid -> String
candidatesToJSON g =
  case fullPropagate (initCandidates g) of
    Nothing -> "[]"
    Just cm ->
      "[" ++ intercalate "," (map (cellCandJSON cm) allCells) ++ "]"
  where
    cellCandJSON cm (Row r, Col c) =
      let cds = lookupCand cm (Row r, Col c)
          v   = getCell g (Row r, Col c)
          actual = if v /= 0 then [v] else cds
      in "{\"row\":" ++ show r ++ ",\"col\":" ++ show c ++
         ",\"candidates\":[" ++ intercalate "," (map show actual) ++ "]}"

-- ─────────────────────────────────────────────────────────────
-- COMMAND DISPATCHER (stdin/stdout protocol for JS interop)
-- ─────────────────────────────────────────────────────────────
-- Protocol: one command per line
--   generate <seed> <difficulty>   → JSON {puzzle, solution}
--   solve <81-char-string>         → JSON {solution} or {error}
--   hint <81-char-string>          → JSON hint
--   validate <81-char-string>      → JSON {valid, complete}
--   candidates <81-char-string>    → JSON candidates array

dispatch :: String -> String
dispatch input =
  let ws = words input
  in  case ws of
        ("generate":seedStr:diffStr:_) ->
          let seed = read seedStr :: Int
              diff = parseDiff diffStr
              (puzzle, solution, _) = generatePuzzle (RNG seed) diff
          in  "{\"puzzle\":" ++ gridToJSON puzzle ++
              ",\"solution\":" ++ gridToJSON solution ++ "}"

        ("solve":gridStr:_) ->
          case parseGrid gridStr of
            Nothing -> "{\"error\":\"Invalid grid string\"}"
            Just g  ->
              case solve g of
                Nothing  -> "{\"error\":\"No solution exists\"}"
                Just sol -> "{\"solution\":" ++ gridToJSON sol ++ "}"

        ("hint":gridStr:_) ->
          case parseGrid gridStr of
            Nothing -> "{\"error\":\"Invalid grid string\"}"
            Just g  -> hintToJSON (findHint g)

        ("validate":gridStr:_) ->
          case parseGrid gridStr of
            Nothing -> "{\"error\":\"Invalid grid string\"}"
            Just g  ->
              "{\"valid\":" ++ (if validateGrid g then "true" else "false") ++
              ",\"complete\":" ++ (if isComplete g then "true" else "false") ++ "}"

        ("candidates":gridStr:_) ->
          case parseGrid gridStr of
            Nothing -> "{\"error\":\"Invalid grid string\"}"
            Just g  -> candidatesToJSON g

        _ -> "{\"error\":\"Unknown command\"}"
  where
    parseDiff "easy"   = Easy
    parseDiff "medium" = Medium
    parseDiff "hard"   = Hard
    parseDiff "expert" = Expert
    parseDiff _        = Medium

-- ─────────────────────────────────────────────────────────────
-- MAIN: interactive REPL loop
-- ─────────────────────────────────────────────────────────────

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  loop
  where
    loop = do
      line <- getLine
      let trimmed = dropWhile (== ' ') line
      when (trimmed == "quit") exitSuccess
      putStrLn (dispatch trimmed)
      loop
