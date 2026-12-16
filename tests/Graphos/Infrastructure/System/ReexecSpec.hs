-- | Re-exec target under a dynamic loader (portable-release-binary, task 2.1).
module Graphos.Infrastructure.System.ReexecSpec where

import Test.Hspec

import Graphos.Infrastructure.System.Reexec

loader :: FilePath
loader = "/lib64/ld-linux-x86-64.so.2"

rtsArgs :: [String]
rtsArgs = ["+RTS", "-M1073741824", "--", "./src"]

spec :: Spec
spec = do
  describe "isDynamicLoader" $ do
    it "recognizes the glibc loaders" $ do
      isDynamicLoader loader `shouldBe` True
      isDynamicLoader "/nix/store/abc-glibc-2.42/lib/ld-linux-x86-64.so.2" `shouldBe` True
      isDynamicLoader "/lib/ld-linux-aarch64.so.1" `shouldBe` True
      isDynamicLoader "/usr/lib/ld.so.1" `shouldBe` True
    it "does not take Graphos for a loader" $ do
      isDynamicLoader "/usr/local/bin/graphos" `shouldBe` False
      isDynamicLoader "/opt/ld/graphos" `shouldBe` False

  describe "splitCmdline" $ do
    it "splits NUL-separated fields and drops the trailing NUL" $
      splitCmdline "/lib64/ld-linux-x86-64.so.2\0./graphos\0./src\0"
        `shouldBe` [loader, "./graphos", "./src"]
    it "keeps empty arguments in the middle" $
      splitCmdline "a\0\0b" `shouldBe` ["a", "", "b"]
    it "is empty for an empty file" $
      splitCmdline "" `shouldBe` []

  describe "loaderProgram" $ do
    it "takes the field after the loader" $
      loaderProgram [loader, "./graphos", "./src"] `shouldBe` Just ([], "./graphos")
    it "keeps the loader options in front of the program" $
      loaderProgram [loader, "--library-path", "/opt/lib", "--inhibit-cache", "./graphos", "x"]
        `shouldBe` Just (["--library-path", "/opt/lib", "--inhibit-cache"], "./graphos")
    it "gives up on an unknown option" $
      loaderProgram [loader, "--list", "./graphos"] `shouldBe` Nothing
    it "gives up when no program follows" $ do
      loaderProgram [loader] `shouldBe` Nothing
      loaderProgram [loader, "--library-path"] `shouldBe` Nothing
      loaderProgram [] `shouldBe` Nothing

  describe "planReexec" $ do
    it "runs the executable itself when it is not a loader" $
      planReexec "/usr/bin/graphos" "/work" ["graphos", "./src"]
        `shouldBe` ReexecDirect "/usr/bin/graphos"
    it "makes the program path absolute against the working directory" $
      planReexec loader "/work" [loader, "./bin/graphos", "./src"]
        `shouldBe` ReexecViaLoader loader [] "/work/bin/graphos"
    it "keeps an absolute program path" $
      planReexec loader "/work" [loader, "/opt/graphos", "./src"]
        `shouldBe` ReexecViaLoader loader [] "/opt/graphos"
    it "reports an unknown program when the command line is unreadable" $
      planReexec loader "/work" [] `shouldBe` ReexecLoaderUnknownProgram loader

  describe "reexecCommand" $ do
    it "runs the executable directly with the RTS arguments" $
      reexecCommand (ReexecDirect "/usr/bin/graphos") rtsArgs
        `shouldBe` Just ("/usr/bin/graphos", rtsArgs)
    it "runs the loader with the absolute program path first" $
      reexecCommand (ReexecViaLoader loader [] "/work/graphos") rtsArgs
        `shouldBe` Just (loader, "/work/graphos" : rtsArgs)
    it "passes the loader options through" $
      reexecCommand (ReexecViaLoader loader ["--library-path", "/opt/lib"] "/work/graphos") rtsArgs
        `shouldBe` Just (loader, ["--library-path", "/opt/lib", "/work/graphos"] ++ rtsArgs)
    it "does not re-exec when the program path is unknown" $
      reexecCommand (ReexecLoaderUnknownProgram loader) rtsArgs `shouldBe` Nothing

  describe "resolveReexecTarget" $
    it "runs the test binary directly (it is not started through a loader)" $ do
      t <- resolveReexecTarget
      case t of
        ReexecDirect _ -> pure ()
        other          -> expectationFailure ("unexpected target: " ++ show other)
