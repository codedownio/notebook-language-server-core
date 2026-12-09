{-# LANGUAGE OverloadedStrings #-}

module Test.IsNotebook (tests, main) where

import Language.LSP.NotebookLanguageServer.Transform.Util (isNotebook)
import Language.LSP.Protocol.Types
import Test.Sandwich


tests :: TopSpec
tests = describe "isNotebook" $ do
  it "takes every notebook format as a notebook" $ do
    isNotebook (Uri "file:///home/main.ipynb") `shouldBe` True
    isNotebook (Uri "file:///home/main.md") `shouldBe` True
    isNotebook (Uri "file:///home/main.typ") `shouldBe` True
    isNotebook (Uri "file:///home/main.tex") `shouldBe` True
    isNotebook (Uri "file:///home/Main.IPYNB") `shouldBe` True

  it "leaves a notebook's shadow document and other files alone" $ do
    isNotebook (Uri "file:///home/main.md.rs") `shouldBe` False
    isNotebook (Uri "file:///home/main.ipynb.hs") `shouldBe` False
    isNotebook (Uri "file:///home/lib.rs") `shouldBe` False
    isNotebook (Uri "file:///home/markdown") `shouldBe` False

main :: IO ()
main = runSandwichWithCommandLineArgs defaultOptions tests
