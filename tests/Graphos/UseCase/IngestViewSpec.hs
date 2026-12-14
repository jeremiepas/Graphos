-- | Catalog document of @GET /api/views@ (view-catalog-api).
module Graphos.UseCase.IngestViewSpec (spec) where

import Test.Hspec
import Data.Aeson (Value(..), toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Vector as V

import Graphos.Domain.View
import Graphos.UseCase.IngestView

mkId :: T.Text -> ViewId
mkId t = maybe (error ("fixture id " <> T.unpack t)) id (mkViewId t)

field :: T.Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (Key.fromText k) o
field _ _ = Nothing

entries :: Value -> [Value]
entries v = case field "views" v of
  Just (Array a) -> V.toList a
  _ -> []

spec :: Spec
spec = describe "Graphos.UseCase.IngestView" $ do
  it "summarizes a valid view with title and counts" $ do
    let s = summarizeViewBytes defaultViewLimits (mkId "a")
              "{\"title\":\"Alpha\",\"nodes\":[{\"id\":\"x\"},{\"id\":\"y\"},{\"id\":\"z\"}],\"edges\":[{\"from\":\"x\",\"to\":\"y\"},{\"from\":\"y\",\"to\":\"z\"}]}"
    [e] <- pure (entries (catalogJSON False [s]))
    field "id" e `shouldBe` Just (String "a")
    field "title" e `shouldBe` Just (String "Alpha")
    field "valid" e `shouldBe` Just (Bool True)
    field "nodes" e `shouldBe` Just (toJSON (3 :: Int))
    field "edges" e `shouldBe` Just (toJSON (2 :: Int))
    field "source" e `shouldBe` Just (String "views/a.json")
    field "error" e `shouldBe` Nothing

  it "lists a malformed view as invalid with its error and no counts" $ do
    let s = summarizeViewBytes defaultViewLimits (mkId "broken") "{\"nodes\": ["
    [e] <- pure (entries (catalogJSON False [s]))
    field "valid" e `shouldBe` Just (Bool False)
    field "title" e `shouldBe` Just (String "broken")
    field "nodes" e `shouldBe` Nothing
    case field "error" e of
      Just (String m) -> m `shouldSatisfy` T.isInfixOf "not valid JSON"
      other -> expectationFailure ("no error: " <> show other)

  it "sorts by id and truncates at the catalog limit" $ do
    let mk i = summarizeViewBytes defaultViewLimits (mkId (T.pack ("v" <> pad i))) "{\"nodes\":[{\"id\":\"a\"}]}"
        pad i = let s = show i in replicate (4 - length s) '0' <> s
        cat = catalogJSON False (map mk (reverse [1 .. catalogLimit + 1 :: Int]))
    length (entries cat) `shouldBe` catalogLimit
    field "truncated" cat `shouldBe` Just (Bool True)
    take 1 (map (field "id") (entries cat)) `shouldBe` [Just (String "v0001")]
    field "truncated" (catalogJSON False [mk (1 :: Int)]) `shouldBe` Just (Bool False)

  it "reports truncated when the listing stopped early" $
    field "truncated" (catalogJSON True []) `shouldBe` Just (Bool True)

  it "never puts an absolute path in source" $
    viewSourcePath (mkId "x") `shouldBe` "views/x.json"
