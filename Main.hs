{-# LANGUAGE BangPatterns #-}
-- Bellman-Ford parallel
-- Compile with:
--    ghc -O2 -threaded Main.hs -o graph -package array -package containers -package time -package random
-- Run with:
--    ./graph - запускає бенчмарки (за замовчуванням)
-- or provide args: ./graph <numVertices> <numEdges> <randomSeed>
-- Important: щоб використовувати кілька ядер, запускати з RTS option, наприклад:
--    ./graph +RTS -N8
--    ./graph +RTS -N8 -RTS 20000 80000 155
-- Код також викликає setNumCapabilities, тож RTS -N не обов'язково

import Control.Concurrent
import Control.Monad
import Data.Array.IO
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IORef
import Data.Time.Clock
import System.Environment
import System.Random
import Text.Printf
import GHC.Conc (setNumCapabilities, getNumCapabilities)

type Vertex = Int
type Weight = Double
type Edge = (Vertex, Vertex, Weight)

inf :: Double
inf = 1/0  -- Infinity

-- Partition list into k chunks (as even as possible)
chunks :: Int -> [a] -> [[a]]
chunks k xs = go xs sizes
  where
    n = length xs
    (q,r) = n `quotRem` k
    sizes = replicate r (q+1) ++ replicate (k-r) q
    go _ [] = []
    go ys (s:ss) = let (h,t) = splitAt s ys in h : go t ss

-- Worker: for its chunk of edges, read current dist array and produce IntMap of best candidate distances
worker :: IOArray Int Double -> [Edge] -> MVar (IntMap Double) -> IO ()
worker distArr edges resultVar = do
  let loop !m [] = putMVar resultVar m
      loop !m ((u,v,w):es) = do
        du <- readArray distArr u
        let cand = du + w
        -- Only consider if du is finite
        let m' = if isInfinite du
                 then m
                 else case IntMap.lookup v m of
                        Nothing -> IntMap.insert v cand m
                        Just old -> if cand < old then IntMap.insert v cand m else m
        loop m' es
  loop IntMap.empty edges

-- Merge all per-thread IntMaps into the shared dist array. Return True if any distance changed.
mergeUpdates :: IOArray Int Double -> [IntMap Double] -> IO Bool
mergeUpdates distArr maps = do
  changedRef <- newIORef False
  forM_ maps $ \mp -> do
    forM_ (IntMap.toList mp) $ \(v,cand) -> do
      cur <- readArray distArr v
      when (cand < cur) $ do
        writeArray distArr v cand
        writeIORef changedRef True
  readIORef changedRef

-- Bellman-Ford parallel: nThreads threads, vertices = numV, edges list, source vertex
-- Returns final dist array (as IOArray)
bellmanFordParallel :: Int -> Int -> [Edge] -> Vertex -> IO (IOArray Int Double)
bellmanFordParallel numV nThreads edges src = do
  -- initialize distances
  distArr <- newArray (0, numV-1) inf :: IO (IOArray Int Double)
  writeArray distArr src 0.0

  let maxIter = numV - 1
      edgeChunks = chunks (max 1 nThreads) edges

  -- iterative relaxation
  let iter 0 = return ()
      iter k = do
        -- spawn workers
        mvars <- forM edgeChunks $ \chunk -> do
          mv <- newEmptyMVar
          _ <- forkIO $ worker distArr chunk mv
          return mv
        -- collect results
        maps <- mapM takeMVar mvars
        -- merge
        changed <- mergeUpdates distArr maps
        if not changed
          then return ()
          else iter (k-1)

  iter maxIter
  return distArr

-- Utility: generate a random directed graph (may contain multi-edges and self-loops)
generateRandomGraph :: Int -> Int -> Int -> [Edge]
generateRandomGraph numV m seed =
  let gen = mkStdGen seed
      (g1,g2) = splitGen gen
      (g3,_) = splitGen g2
      us = randomRs (0, numV-1) g1
      vs = randomRs (0, numV-1) g2
      ws = randomRs (1, 10) g3  -- weights 1..10
  in take m $ zipWith3 (\u v w -> (u,v, fromIntegral (w :: Int))) us vs ws

-- Run one benchmark (set number of capabilities to threads, run algorithm and measure time)
runOnce :: Int -> Int -> Int -> [Edge] -> Vertex -> IO (Double, [Double])
runOnce numV threads seed edges src = do
  -- set runtime capabilities
  putStrLn $ "Setting runtime capabilities to " ++ show threads
  setNumCapabilities threads
  caps <- getNumCapabilities
  putStrLn $ "GHC runtime capabilities: " ++ show caps
  
  -- run algorithm
  start <- getCurrentTime
  distArr <- bellmanFordParallel numV threads edges src
  end <- getCurrentTime
  let diff = realToFrac (diffUTCTime end start) :: Double

  -- read distances into list
  dists <- forM [0..numV-1] $ \i -> readArray distArr i
  return (diff, dists)

-- Quick sanity check of distances: we will print some sample distances and min/max finite distance
summarizeDists :: [Double] -> String
summarizeDists ds =
  let finite = filter (not . isInfinite) ds
  in if null finite
     then "no reachable vertices"
     else printf "min=%.2f, max=%.2f, reachable=%d" (minimum finite) (maximum finite) (length finite)

main :: IO ()
main = do
  args <- getArgs
  let (numV, numE, seed) = case args of
        (a:b:c:_) -> (read a, read b, read c)
        (a:b:_)   -> (read a, read b, 42)
        _         -> (1000, 8000, 42)  -- defaults

  printf "Vertices: %d, Edges: %d, seed: %d\n" numV numE seed

  let edges = generateRandomGraph numV numE seed
      src = 0

  -- choose thread counts to test; you can change this list
  let threadCounts = [1,2,4,8]

  results <- forM threadCounts $ \t -> do
    putStrLn $ "\n--- Running with " ++ show t ++ " thread(s) ---"
    (tme, dists) <- runOnce numV t seed edges src
    putStrLn $ "Time (seconds): " ++ show tme
    putStrLn $ "Distances summary: " ++ summarizeDists dists
    return (t, tme)

  putStrLn "\n=== Summary ==="
  forM_ results $ \(t,tm) -> putStrLn $ printf "threads=%2d  time=%.4f s" t tm

  putStrLn "\nDone."
