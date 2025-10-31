{-# LANGUAGE BangPatterns #-}

module Main where

import Control.Parallel.Strategies
import Text.Printf (printf)


f :: Double -> Double
f x = x * sin x + x * cos x



type Integrator = (Double -> Double) -> Double -> Double -> Int -> Double

sumInt :: Int -> Int -> (Int -> Double) -> Double
sumInt lo hi func = go lo 0.0
  where
    go !i !acc
      | i > hi    = acc
      | otherwise = let !acc' = acc + func i in go (i+1) acc'

trap :: Integrator
trap g a b n
  | n <= 0    = error "trap: n має бути > 0"
  | otherwise =
      let h = (b - a) / fromIntegral n -- крок
          s = if n <= 1
                then 0.0
                else sumInt 1 (n-1) (\i -> g (a + h * fromIntegral i)) -- обраховується сума внутрішніх точок
      in h * (0.5 * g a + s + 0.5 * g b) -- обраховуємо за формулою трапецій


simpleParallelIntegrate :: Integrator -> (Double -> Double) -> Double -> Double -> Int -> Double
simpleParallelIntegrate integ g a b n =

    let numChunks = 100
        chunkSize = ceiling (fromIntegral n / fromIntegral numChunks)
        h = (b - a) / fromIntegral n -- крок

        indices = take numChunks $ iterate (+ chunkSize) 0 -- створюємо список і беремо перші 100 елментів для індексів
        chunks = [ (startIdx, min n (startIdx + chunkSize)) | startIdx <- indices ] 
        
        processChunk (startIdx, endIdx) =
            let a' = a + fromIntegral startIdx * h
                b' = a + fromIntegral endIdx * h
                n' = endIdx - startIdx
            in if n' <= 0 then 0.0 else integ g a' b' n'

        partialIntegrals = map processChunk chunks `using` parList rdeepseq

    in sum partialIntegrals

adaptiveIntegratePar :: Integrator -> (Double -> Double) -> Double -> Double -> Double -> Int -> (Double, Int)
adaptiveIntegratePar integ g a b eps n0 =
  let factor = 1/3 
      
      -- Функція обчислення
      integrate n' = simpleParallelIntegrate integ g a b n'
      
      go !n =
        let !i1 = integrate n
            !i2 = integrate (2*n)
            !err = abs (i2 - i1) * factor
        in if err < eps
             then (i2, 2*n)
             else go (2*n)

  in go (max 2 n0)


main :: IO ()
main = do
    let a = 0.0
        b = 20.0
        eps = 1e-10
        n0 = 1000

    -- Примусове обчислення результату
    let !(!resPar, !_stepsPar) = adaptiveIntegratePar trap f a b eps n0
    printf "%.12f\n" resPar