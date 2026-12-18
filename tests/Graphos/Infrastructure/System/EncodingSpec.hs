-- | UTF-8 under the C locale (portable-release-binary, task 2.2).
module Graphos.Infrastructure.System.EncodingSpec where

import Test.Hspec

import Graphos.Infrastructure.System.Encoding

envOf :: [(String, String)] -> String -> Maybe String
envOf vars k = lookup k vars

spec :: Spec
spec = do
  describe "effectiveCtypeLocale" $ do
    it "prefers LC_ALL, then LC_CTYPE, then LANG" $ do
      effectiveCtypeLocale (envOf [("LANG", "fr_FR.UTF-8"), ("LC_CTYPE", "C"), ("LC_ALL", "de_DE.UTF-8")])
        `shouldBe` Just "de_DE.UTF-8"
      effectiveCtypeLocale (envOf [("LANG", "fr_FR.UTF-8"), ("LC_CTYPE", "C")])
        `shouldBe` Just "C"
      effectiveCtypeLocale (envOf [("LANG", "fr_FR.UTF-8")]) `shouldBe` Just "fr_FR.UTF-8"
    it "skips variables set to the empty string" $
      effectiveCtypeLocale (envOf [("LC_ALL", ""), ("LANG", "C.UTF-8")]) `shouldBe` Just "C.UTF-8"
    it "is Nothing when nothing is set" $
      effectiveCtypeLocale (envOf []) `shouldBe` Nothing

  describe "needsUtf8Override" $ do
    it "forces UTF-8 under an unset locale" $
      needsUtf8Override (envOf []) `shouldBe` True
    it "forces UTF-8 under C and POSIX" $ do
      needsUtf8Override (envOf [("LANG", "C")]) `shouldBe` True
      needsUtf8Override (envOf [("LC_ALL", "POSIX")]) `shouldBe` True
      needsUtf8Override (envOf [("LANG", "fr_FR.UTF-8"), ("LC_ALL", "C")]) `shouldBe` True
    it "leaves a user-set locale alone" $ do
      needsUtf8Override (envOf [("LANG", "C.UTF-8")]) `shouldBe` False
      needsUtf8Override (envOf [("LANG", "fr_FR.UTF-8")]) `shouldBe` False
      needsUtf8Override (envOf [("LC_CTYPE", "en_US.ISO-8859-1")]) `shouldBe` False
