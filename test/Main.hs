{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Lens
import Control.Monad
import CMarkGFM qualified
import Data.ByteString qualified as B
import Data.Either qualified as E
import Data.Text qualified as T
import Data.Text.Encoding qualified as Encoding
import Data.Text.IO qualified as TIO
import MatlabMark qualified
import MyLib qualified
import MyMark qualified
import System.Directory qualified as D
import System.Directory.Tree qualified as DT
import System.FilePath qualified as F
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "inline math node structure" $ do
    it "prints the parsed markdown nodes" $ do
      _content <- TIO.readFile ("test" F.</> "inline-math-with-single-dollar.md")
      let node = CMarkGFM.commonmarkToNode [] [CMarkGFM.extTable] _content
      printNode 0 node
    it "converts the sample inline math expressions" $ do
      content <- TIO.readFile ("test" F.</> "inline-math-with-single-dollar.md")
      let node = MyMark.rewriteLocalImages id $ CMarkGFM.commonmarkToNode [] [CMarkGFM.extTable] content
          converted = T.intercalate "\n" (textNodes node)
      putStrLn "---- converted text ----"
      print converted
      putStrLn "---- -------------- ----"
      converted `shouldSatisfy` T.isInfixOf "$`\\displaystyle \\frac{2,G,M,m,x,{\\left("
      converted `shouldSatisfy` T.isInfixOf "$`A`$ and $`B`$"
      converted `shouldSatisfy` T.isInfixOf " $`F_{\\textrm{AB}}`$ "
      converted `shouldSatisfy` T.isInfixOf " $`F_{\\textrm{BA}}`$ "
      converted `shouldSatisfy` T.isInfixOf "on $`B`$ by $`A`$,"
      converted `shouldSatisfy` T.isInfixOf "by $`B`$."
  describe "changeMatlabMarkdownDelimeters" $ do
    it "matlab answers markdown test" $ do
      matlab
  describe "MyLib.someFunc" $ do
    it "asset build test" $ do
      testCase

printNode :: Int -> CMarkGFM.Node -> IO ()
printNode depth (CMarkGFM.Node position nodeType children) = do
  putStrLn $ replicate (2 * depth) ' ' ++ show (position, nodeType)
  mapM_ (printNode (depth + 1)) children

textNodes :: CMarkGFM.Node -> [T.Text]
textNodes (CMarkGFM.Node _ nodeType children) =
  case nodeType of
    CMarkGFM.TEXT content -> content : concatMap textNodes children
    _ -> concatMap textNodes children

isEmptyDir :: DT.DirTree a -> Bool
isEmptyDir (DT.Dir _ xs) = null xs
isEmptyDir _ = False

makeComparable :: DT.AnchoredDirTree a -> [DT.DirTree a]
makeComparable = filter (not . isEmptyDir) . DT.flattenDir . set DT._name "" . view DT._dirTree

testCase :: IO ()
testCase =
  do
    let expect = "test" F.</> "expect"
    let dst = "test" F.</> "dst"
    let src = "test" F.</> "answers-db"
    _ <- MyLib.someFunc "prefix" src dst
    let reader x = do
          b <- B.readFile x
          return $ E.fromRight (T.pack $ F.takeBaseName x ++ ": " ++ show (B.length b)) $ Encoding.decodeUtf8' b
    a <- set DT._name "" . view DT._dirTree <$> DT.readDirectoryWith reader dst
    b <- set DT._name "" . view DT._dirTree <$> DT.readDirectoryWith reader expect
    a `shouldBe` b

matlab :: IO ()
matlab =
  do
    node <- MatlabMark.readMatlabMD $ "test" F.</> "matlab-short.md"
    let dst = "test" F.</> "matlab-dst"
    exists <- D.doesDirectoryExist dst
    when exists $ D.removeDirectoryRecursive dst
    D.createDirectoryIfMissing True dst
    MatlabMark.generateMatlabAnswersDB dst node
    a <- makeComparable <$> DT.readDirectoryWith TIO.readFile dst
    b <- makeComparable <$> DT.readDirectoryWith TIO.readFile ("test" F.</> "matlab-expect")
    zipWithM_ shouldBe a b
