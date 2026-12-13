module Test.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Test.Assert (assertEqual)
import Test.QuickCheck (Result(..), checkResults, mkSeed, quickCheck, quickCheck', quickCheckGen', quickCheckPure', (===), (/==), (<?), (<=?), (>?), (>=?), (<?>))
import Test.QuickCheck.Gen (chooseInt)

main :: Effect Unit
main = do
  quickCheck \n -> (n :: Int) + 1 > n
  quickCheck' 50 \n -> (n :: Int) * 2 === n + n
  quickCheck' 50 \n -> (n :: Int) + 1 /== n
  quickCheck' 25 \n -> (n :: Int) <? n + 1
  quickCheck' 25 \n -> (n :: Int) <=? n
  quickCheck' 25 \n -> (n :: Int) + 1 >? n
  quickCheck' 25 \n -> (n :: Int) >=? n

  quickCheckGen' 50 do
    x <- chooseInt 10 20
    pure (x >= 10 && x <= 20 <?> "out of range: " <> show x)

  -- Arbitrary instances for arrays, strings, maybe, either, tuple, records
  quickCheck' 20 \(xs :: Array Int) -> Array.reverse (Array.reverse xs) === xs
  quickCheck' 20 \(s :: String) -> s <> "" === s
  quickCheck' 20 \(m :: Maybe Int) -> case m of
    Nothing -> true
    Just n -> n == n
  quickCheck' 20 \(e :: Either Int Boolean) -> case e of
    Left n -> n == n
    Right b -> b == b
  quickCheck' 20 \(Tuple a b :: Tuple Int String) -> Tuple a b === Tuple a b
  quickCheck' 20 \(r :: { x :: Int, y :: Boolean }) -> r.x == r.x && r.y == r.y

  -- Pure deterministic checkResults & failure reporting
  let seed = mkSeed 42
  let passSummary = checkResults (quickCheckPure' seed 20 \n -> (n :: Int) + 0 == n)
  assertEqual { actual: passSummary.total, expected: 20 }
  assertEqual { actual: passSummary.successes, expected: 20 }

  let failSummary = checkResults (quickCheckPure' seed 5 \n -> (n :: Int) /= n)
  assertEqual { actual: failSummary.total, expected: 5 }
  assertEqual { actual: failSummary.successes, expected: 0 }

  assertEqual
    { actual: case (1 === 1) of
        Success -> true
        Failed _ -> false
    , expected: true
    }
