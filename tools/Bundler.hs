module Main where

import Data.Char (isSpace)
import Data.List (foldl', isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.FilePath ((</>))

data ModuleInfo = ModuleInfo
  { miPragmas :: [String],
    miMyDeps :: [String],
    miOtherImports :: [[String]], -- each inner list is one import (possibly multiline)
    miBody :: [String]
  }

moduleToFile :: String -> FilePath
moduleToFile name = "src" </> map (\c -> if c == '.' then '/' else c) name ++ ".hs"

isMyMod :: String -> Bool
isMyMod = isPrefixOf "My"

-- Extract the module name from the first line of an import group.
-- "import MyFoo.Bar (...)" -> "MyFoo.Bar"
-- "import qualified MyFoo.Bar as X" -> "MyFoo.Bar"
importModName :: String -> String
importModName line = case words line of
  (_ : "qualified" : name : _) -> name
  (_ : name : _) -> name
  _ -> ""

-- Parse a Haskell source file into its components.
parseModule :: String -> ModuleInfo
parseModule src =
  let ls = lines src
      (pragmas, r0) = span isPragmaLine ls
      r1 = skipModDecl (dropWhile null r0)
      (groups, body) = collectImports r1
      (myDeps, otherImps) = partitionGroups groups
   in ModuleInfo pragmas myDeps otherImps body
  where
    isPragmaLine l = "{-#" `isPrefixOf` dropWhile isSpace l

    -- Skip past "module ... where", handling multiline declarations.
    skipModDecl [] = []
    skipModDecl (l : ls)
      | "module " `isPrefixOf` l =
          if "where" `elem` words l then ls else scanWhere ls
      | otherwise = l : ls

    scanWhere [] = []
    scanWhere (l : ls)
      | "where" `elem` words l = ls
      | otherwise = scanWhere ls

    -- Collect import groups. Each group is the first "import" line plus any
    -- continuation lines that start with whitespace. Blank lines are skipped.
    -- Stops at the first non-blank non-import line (= start of body).
    collectImports ls = go ls []
      where
        go [] acc = (reverse acc, [])
        go (l : ls') acc
          | null l = go ls' acc
          | "import " `isPrefixOf` l =
              let (conts, rest) = span isCont ls'
               in go rest ((l : conts) : acc)
          | otherwise = (reverse acc, l : ls')
        isCont l = not (null l) && isSpace (head l)

    partitionGroups groups =
      let myGs = filter (isMyMod . importModName . head) groups
          otherGs = filter (not . isMyMod . importModName . head) groups
       in (map (importModName . head) myGs, otherGs)

-- Recursively load all transitive My* dependencies.
loadModules :: [String] -> IO (Map.Map String ModuleInfo)
loadModules initMods = go initMods Set.empty Map.empty
  where
    go [] _ acc = return acc
    go (m : ms) seen acc
      | Set.member m seen = go ms seen acc
      | otherwise = do
          content <- readFile (moduleToFile m)
          let info = parseModule content
              seen' = Set.insert m seen
              newDeps = filter (`Set.notMember` seen') (miMyDeps info)
          go (newDeps ++ ms) seen' (Map.insert m info acc)

-- Topological sort via DFS post-order; returns dependencies before dependents.
topoSort :: Map.Map String ModuleInfo -> [String] -> [String]
topoSort modMap roots = reverse $ snd $ foldl' visit (Set.empty, []) roots
  where
    visit (vis, acc) m
      | Set.member m vis = (vis, acc)
      | otherwise =
          let vis' = Set.insert m vis
              deps = maybe [] miMyDeps (Map.lookup m modMap)
              (vis'', acc') = foldl' visit (vis', acc) deps
           in (vis'', m : acc')

-- Assemble the final bundled source.
bundle :: ModuleInfo -> Map.Map String ModuleInfo -> String
bundle mainInfo modMap =
  let sorted = topoSort modMap (miMyDeps mainInfo)
      modInfos = map (modMap Map.!) sorted
      allPragmas = nub (concatMap miPragmas modInfos ++ miPragmas mainInfo)
      allImports = nub (concatMap miOtherImports modInfos ++ miOtherImports mainInfo)
      modSecs = concatMap renderMod (zip sorted modInfos)
      mainSec = "-- >>> Main <<<" : miBody mainInfo
   in unlines $
        allPragmas
          ++ [""]
          ++ concat allImports
          ++ [""]
          ++ modSecs
          ++ mainSec
  where
    renderMod (name, info) =
      ("-- >>> Bundled from: " ++ name ++ " <<<")
        : miBody info
        ++ ["-- >>> End of: " ++ name ++ " <<<", "", ""]

main :: IO ()
main = do
  args <- getArgs
  let path = case args of (f : _) -> f; [] -> "app/Main.hs"
  content <- readFile path
  let mainInfo = parseModule content
  modMap <- loadModules (miMyDeps mainInfo)
  putStr (bundle mainInfo modMap)
