{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
module UnitTests.Generically (genericallyTests) where

import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import GHC.Generics (Generic, Generic1)
import GHC.Generics.Generically (Generically (..), Generically1 (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

-- The list methods of instances derived via Generically and Generically1
-- must agree with the class defaults, which D and D1 use.

data D = D Int String
  deriving (Eq, Generic, Show)

instance FromJSON D
instance ToJSON D where
    toEncoding = genericToEncoding defaultOptions

data G = G Int String
  deriving (Eq, Generic, Show)
  deriving (FromJSON, ToJSON) via Generically G

data D1 a = D1 a Int
  deriving (Eq, Generic1, Show)

instance FromJSON1 D1
instance ToJSON1 D1

data G1 a = G1 a Int
  deriving (Eq, Generic1, Show)
  deriving (FromJSON1, ToJSON1) via Generically1 G1

toD :: G -> D
toD (G i s) = D i s

toD1 :: G1 a -> D1 a
toD1 (G1 a i) = D1 a i

ds :: [D]
ds = [D 1 "a", D 2 "b"]

gs :: [G]
gs = [G 1 "a", G 2 "b"]

d1s :: [D1 Bool]
d1s = [D1 True 1, D1 False 2]

g1s :: [G1 Bool]
g1s = [G1 True 1, G1 False 2]

-- A list, a value that is not an array, and a list whose last element has
-- a bad field.
inputs :: [Value] -> [Value]
inputs good = [toJSON good, String "x", toJSON (good ++ [toJSON [Null, Null]])]

genericallyTests :: TestTree
genericallyTests = testGroup "Generically list methods"
    [ testCase "toJSONList" $ toJSONList gs @?= toJSONList ds
    , testCase "toEncodingList" $ toEncodingList gs @?= toEncodingList ds
    , testCase "parseJSONList" $ mapM_
        (\v -> fmap (map toD) (parseEither parseJSONList v)
            @?= parseEither parseJSONList v)
        (inputs (map toJSON ds))
    , testCase "liftToJSONList" $
        liftToJSONList omitField toJSON toJSONList g1s
            @?= liftToJSONList omitField toJSON toJSONList d1s
    , testCase "liftToEncodingList" $
        liftToEncodingList omitField toEncoding toEncodingList g1s
            @?= liftToEncodingList omitField toEncoding toEncodingList d1s
    , testCase "liftParseJSONList" $ mapM_
        (\v -> fmap (map toD1) (parseEither parse1 v) @?= parseEither parse1 v)
        (inputs (map toJSON1 d1s))
    ]
  where
    parse1 :: FromJSON1 f => Value -> Parser [f Bool]
    parse1 = liftParseJSONList omittedField parseJSON parseJSONList
