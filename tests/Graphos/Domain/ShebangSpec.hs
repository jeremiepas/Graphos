{-# LANGUAGE OverloadedStrings #-}
-- | The pure shebang rule (shell-script-extraction 1.1; multi-format-input,
-- "Extensionless scripts are detected by shebang").
module Graphos.Domain.ShebangSpec (spec) where

import Test.Hspec

import Graphos.Domain.Shebang

spec :: Spec
spec = describe "shebangLanguage (shell-script-extraction)" $ do
  it "reads a direct interpreter path" $ do
    shebangLanguage "#!/bin/bash" `shouldBe` Just ScriptShell
    shebangLanguage "#!/bin/sh" `shouldBe` Just ScriptShell
    shebangLanguage "#! /bin/zsh" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/python3" `shouldBe` Just ScriptPython

  it "follows env, its options and its assignments" $ do
    shebangLanguage "#!/usr/bin/env bash" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env -S bash -e" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env -i PATH=/bin dash" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env node" `shouldBe` Just ScriptJavaScript
    shebangLanguage "#!/usr/bin/env ruby" `shouldBe` Just ScriptRuby

  it "skips the values of env -u, -C, -P and their long forms" $ do
    shebangLanguage "#!/usr/bin/env -u FOO bash" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env --unset FOO python3" `shouldBe` Just ScriptPython
    shebangLanguage "#!/usr/bin/env --unset=FOO bash" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env -C /tmp sh" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/env --chdir /tmp ruby" `shouldBe` Just ScriptRuby
    shebangLanguage "#!/usr/bin/env -P /bin perl" `shouldBe` Just ScriptPerl
    shebangLanguage "#!/usr/bin/env -u bash" `shouldBe` Nothing

  it "drops trailing version digits of the interpreter" $ do
    shebangLanguage "#!/usr/bin/env python3.12" `shouldBe` Just ScriptPython
    shebangLanguage "#!/usr/bin/python2" `shouldBe` Just ScriptPython
    shebangLanguage "#!/usr/local/bin/perl5" `shouldBe` Just ScriptPerl
    shebangLanguage "#!/bin/ksh93" `shouldBe` Just ScriptShell

  it "tolerates a trailing carriage return and arguments" $ do
    shebangLanguage "#!/bin/bash -eu\r" `shouldBe` Just ScriptShell
    shebangLanguage "#!/usr/bin/perl -w" `shouldBe` Just ScriptPerl

  it "leaves unknown interpreters and non-shebang lines undetected" $ do
    shebangLanguage "#!/usr/bin/env fish" `shouldBe` Nothing
    shebangLanguage "#!/usr/bin/awk -f" `shouldBe` Nothing
    shebangLanguage "#!/usr/bin/env" `shouldBe` Nothing
    shebangLanguage "#!" `shouldBe` Nothing
    shebangLanguage "# just a comment" `shouldBe` Nothing
    shebangLanguage "MIT License" `shouldBe` Nothing
    shebangLanguage "" `shouldBe` Nothing

  it "maps each language to the primary extension of its default extractor" $ do
    map scriptExtension [minBound .. maxBound] `shouldBe` [".sh", ".py", ".js", ".rb", ".pl"]
    shebangExtension "#!/usr/bin/env bash" `shouldBe` Just ".sh"
    shebangExtension "#!/usr/bin/env fish" `shouldBe` Nothing
