module MicroCabal.Main where
import Control.Monad
import Data.Char(toLower)
import Data.IORef
import Data.List
import Data.Maybe
import Data.Version
import System.Environment
import System.Exit
import System.Directory
import qualified System.Info as I
import Text.Read
import MicroCabal.Backend.GHC
import MicroCabal.Backend.MHS
import MicroCabal.Cabal
import MicroCabal.Env
import MicroCabal.Glob
import MicroCabal.Normalize
import MicroCabal.Parse
import MicroCabal.StackageList
import MicroCabal.Unix
--import MicroCabal.YAML

-- Update cabal file when this changes
version :: String
version = "MicroCabal 0.5.11.0"

main :: IO ()
main = do
  (env, args) <- decodeCommonArgs =<< setupEnv

  when (verbose env > 0) $
    putStrLn $ "Env=" ++ show env

  case args of
    [] -> usage
    ["--version"]  -> putStrLn version
    "build"   : as -> decodeGit cmdBuild   env as
    "test"    : as ->           cmdTest    env as
    "clean"   : as ->           cmdClean   env as
    "fetch"   : as -> decodeGit cmdFetch   env as
    "help"    : as ->           cmdHelp    env as
    "install" : as -> decodeGit cmdInstall env as
    "parse"   : as ->           cmdParse   env as
    "update"  : as ->           cmdUpdate  env as
    _ -> usage

setupEnv :: IO Env
setupEnv = do
  cdirm <- lookupEnv "CABALDIR"
  home <- getEnv "HOME"
  let cdir = fromMaybe (home </> ".mcabal") cdirm
      env = Env{ instDir = cdir, distDir = "dist-mcabal", pkgPath = Nothing, verbose = 0, depth = 0, eflags = [],
                 backend = error "backend undefined", recursive = False, targets = [TgtLib, TgtFor, TgtExe],
                 gitRepo = Nothing, gitRef = Nothing, dryRun = False, useNightly = True, subDir = Nothing, compOptions = [] }
  be <- mhsBackend env
  return env{ backend = be }

decodeCommonArgs :: Env -> IO (Env, [String])
decodeCommonArgs env = do
  let loop e ("-v"           : as) = loop e{ verbose = verbose e + 1 } as
      loop e ("-q"           : as) = loop e{ verbose = -1 } as
      loop e ("-r"           : as) = loop e{ recursive = True } as
      loop e (('-':'f':s)    : as) = loop e{ eflags = decodeCabalFlags s ++ eflags e } as
      loop e (('-':'C':s)    : as) = loop e{ instDir = s } as
      loop e ("-a"           : as) = loop e{ pkgPath = Nothing } as
      loop e (('-':'a':s)    : as) = loop e{ pkgPath = Just $ maybe s (++ (':' : s)) (pkgPath e) } as
      loop e ("--ghc"        : as) = do be <- ghcBackend env; loop e{ backend = be } as
      loop e ("--mhs"        : as) = do be <- mhsBackend env; loop e{ backend = be } as
      loop e ("--dry-run"    : as) = loop e{ dryRun = True } as
      loop e ("--nightly"    : as) = loop e{ useNightly = True } as
      loop e ("--no-nightly" : as) = loop e{ useNightly = False } as
      loop e (a              : as) | Just r <- stripPrefix "--options=" a
                                   = loop e{ compOptions = compOptions e ++ [r] } as
                                   | Just r <- stripPrefix "--install=" a
                                   = loop e{ instDir = r } as
      loop e as = return (e, as)
  loop env =<< getArgs

decodeCabalFlags :: String -> [(Name, Bool)]
decodeCabalFlags = map f . words
  where f ('-':s) = (s, False)
        f s       = (s, True)

usage :: IO ()
usage = do
  env <- setupEnv
  cmdHelp env []
  exitWith (ExitFailure 1)

-----------------------------------------

-- Package list
packageListName :: FilePath
packageListName = "packages.txt"

-- Local name for snapshot list
snapshotsName :: FilePath
snapshotsName = "snapshots.json"

-- Local name for snapshot
snapshotName :: FilePath
snapshotName = "snapshot.yaml"

-- Name of the nightly snapshot
nightlyName :: String
nightlyName = "nightly"

-- This is a JSON document enumerating all releases.
stackageSourceList :: URL
stackageSourceList = URL "https://stackage-haddock.haskell.org/snapshots.json"

-- prefix of URL for actual snapshot
snapshotSource :: String
snapshotSource = "https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master/" -- lts/22/13.yaml

-- XXX This needs improvement
getBestStackage :: Env -> IO URL
getBestStackage env = do
  -- Get source list
  let dir = instDir env
      fsnaps = dir </> snapshotsName
  wget env stackageSourceList fsnaps
  file <- readFile fsnaps
  let snaps = parseSnapshots fsnaps file
      (snap, snap') =
        if useNightly env then
          -- Pick nightly snapshot
          let asnap = fromMaybe (error "no nightly snapshot found") $ lookup nightlyName snaps
              fixLeading0 ('/':'0':cs) = '/' : fixLeading0 cs
              fixLeading0 (c:cs) = c : fixLeading0 cs
              fixLeading0 cs = cs
          in  (asnap, fixLeading0 $ map (\ c -> if c == '-' then '/' else c) asnap)
        else
          -- Pick LTS snapshot
          let asnap = snd $ last $
                     [(0::Int, error "no lts snapshots found")] ++
                     sort [ (l, r) | (lp, r) <- snaps, Just l <- [stripPrefix "lts-" lp >>= readMaybe] ]
          in  (asnap, map (\ c -> if c == '-' || c == '.' then '/' else c) asnap)

      snapURL = URL $ snapshotSource ++ snap' ++ ".yaml"
  message env 1 $ "Picking Stackage snapshot " ++ snap
  return $ snapURL

cmdUpdate :: Env -> [String] -> IO ()
cmdUpdate env [] = do
  message env 0 "Retrieving Stackage package list"
  let dir = instDir env
      stk = dir </> snapshotName
      fpkgs = dir </> packageListName
  mkdir env dir
  url <- getBestStackage env
  wget env url stk
  file <- readFile stk
  dist <- getDistPkgs
  let yml = parseYAML stk file
      pkgs = map hackName $ yamlToStackageList yml ++ dist
      ghcVersion = yamlToGHCVersion yml
      hackName s = s{ stName = n, stVersion = v } where (n, v) = patchName (backend env) env (stName s, stVersion s)
--  putStrLn $ "==== " ++ ghcVersion
--  putStrLn $ showYAML yml
--  putStrLn $ show pkgs
  message env 1 $ "Write package list to " ++ fpkgs
  writeFile fpkgs $ unlines $ map showPackage pkgs
  writeFile (dir </> "ghc-version") ghcVersion
cmdUpdate _ _ = usage

-- These packages are part of the ghc distribution, so they are
-- not in the stackage list.
-- XXX What to do about versions?
-- XXX more...
-- Should get these from global-hints (?)
-- https://raw.githubusercontent.com/commercialhaskell/stackage-content/master/stack/global-hints.yaml
getDistPkgs :: IO [StackagePackage]
getDistPkgs = return distPkgs

distPkgs :: [StackagePackage]
distPkgs =
--  [ StackagePackage "array"        (makeVersion [0,5,8,0])    False []  -- built in
  [ StackagePackage "binary"       (makeVersion [0,8,9,3])    False []
  , StackagePackage "containers"   (makeVersion [0,8,1])      False []
--  , StackagePackage "deepseq"      (makeVersion [1,6,0,0])  False []  -- built in
  , StackagePackage "exceptions"   (makeVersion [0,10,11])    False []
  , StackagePackage "filepath"     (makeVersion [1,5,5,0])    False []
--  , StackagePackage "ghc-compat"   (makeVersion [0,5,11,0])   False []  -- built in
  , StackagePackage "mtl"          (makeVersion [2,3,2])      False []
  , StackagePackage "os-string"    (makeVersion [2,0,10])     False []
  , StackagePackage "parsec"       (makeVersion [3,1,18,0])   False []
  , StackagePackage "pretty"       (makeVersion [1,1,3,6])    False []
  , StackagePackage "terminfo"     (makeVersion [0,4,1,7])    False []
  , StackagePackage "time"         (makeVersion [1,15])       False []
  , StackagePackage "transformers" (makeVersion [0,6,2,0])    False []
  , StackagePackage "unix"         (makeVersion [2,8,7,0])    False []
  , StackagePackage "xhtml"        (makeVersion [3000,2,2,1]) False []
-- 
  , StackagePackage "canvhs"       (makeVersion [0,2,2,0])    False []
  ]

-----------------------------------------

hackageSrcURL :: String
hackageSrcURL = "https://hackage.haskell.org/package/"

getPackageList :: Env -> IO [StackagePackage]
getPackageList env = do
  let dir = instDir env
      fpkgs = dir </> packageListName
  b <- doesFileExist fpkgs
  when (not b) $ do
    message env 0 "No package list, running 'update' command"
    cmdUpdate env []
  map readPackage . lines <$> readFile fpkgs

getPackageInfo :: Env -> PackageName -> IO StackagePackage
getPackageInfo env pkg = do
  pkgs <- getPackageList env
  return $ fromMaybe (error $ "getPackageInfo: no package " ++ pkg) $ listToMaybe $ filter ((== pkg) . stName) pkgs

dirPackage :: Env -> FilePath
dirPackage env = instDir env </> "packages"

dirForPackage :: Env -> StackagePackage -> FilePath
dirForPackage env st = dirPackage env </> stName st ++ "-" ++ showVersion (stVersion st)

cmdFetch :: Env -> [String] -> IO ()
cmdFetch env [pkg] = do
  st <- getPackageInfo env pkg
  let pkgs = stName st ++ "-" ++ showVersion (stVersion st)
      url  = URL $ hackageSrcURL ++ pkgs </> pkgz
      pkgz = pkgs ++ ".tar.gz"
      pdir = dirForPackage env st
      file = pdir ++ ".tar.gz"
  rmrf env pdir            -- remove existing directory
  case gitRepo env of
    Nothing -> do
      -- Doing a regular hackage fetch.
      message env 1 $ "Fetching from Hackage " ++ pkgz
      mkdir env pdir
      wget env url file
      message env 1 $ "Unpacking " ++ pkgz ++ " in " ++ pdir
      tarx env (dirPackage env) file
    Just repo -> do
      -- Doing a git fetch.
      -- With --git we will always fetch, blowing away the old repo.
      message env 1 $ "Fetching from git repo " ++ repo
      gitClone env pdir (URL repo) (GitRef <$> gitRef env)
cmdFetch _ _ = usage

-----------------------------------------

findCabalFile :: Env -> IO FilePath
findCabalFile _env = do
  ns <- listDirectory "."
  case filter (".cabal" `isSuffixOf`) ns of
    []  -> error "no PKG.cabal file"
    [n] -> return n
    xs  -> error $ "multiple PKG.cabal files: " ++ show xs

cmdBuild :: Env -> [String] -> IO ()
cmdBuild env args = void $ buildCmd env args

-- Returns the Cabal flag assignment that was used.
buildCmd :: Env -> [String] -> IO [(Name, Bool)]
buildCmd env [] = build env
buildCmd env [apkg] = do
  let pkg = fst $ patchName (backend env) env (apkg, undefined)
  message env 0 $ "Build package " ++ pkg
  st <- getPackageInfo env pkg
  let dir = dirForPackage env st
  b <- doesDirectoryExist dir
  when (not b || isJust (gitRepo env)) $ do
    message env 0 $ "Running 'fetch " ++ pkg ++ "'"
    cmdFetch env [pkg]
  message env 0 $ "Building in " ++ dir
  let dir' = maybe dir (dir </>) (subDir env)
  setCurrentDirectory dir'
  buildCmd env []
buildCmd _ _ = usage >> return []

cmdTest :: Env -> [String] -> IO ()
cmdTest env [] = void $ build env { targets = TgtTst : targets env }
cmdTest _ _ = usage

getGlobal :: Cabal -> Section
getGlobal (Cabal sects) =
  fromMaybe (error "no global section") $ listToMaybe [ s | s@(Section "global" _ _) <- sects ]

makeDataPrefix :: Env -> Section -> FilePath
makeDataPrefix env (Section _ _ glob) =
  let name = getFieldString glob "name"
      vers = getVersion glob "version"
      pkgVers = name ++ "-" ++ showVersion vers
      dataPrefix = instDir env </> compiler (backend env) </> "packages" </> pkgVers
  in  dataPrefix

createPathFile :: Env -> Section -> IO ()
createPathFile env gsect@(Section _ _ glob) = do
  let vers = getVersion glob "version"
      name = getFieldString glob "name"
      mdlName = "Paths_" ++ map (\ c -> if c == '-' then '_' else c) name
      pathName = pathModuleDir env </> mdlName ++ ".hs"
      dataPrefix = makeDataPrefix env gsect
      dataDir = dataPrefix </> "data"
  message env 1 $ "Creating path module " ++ pathName
  mkdir env (pathModuleDir env)
  writeFile pathName $
    "module " ++ mdlName ++ " where\n" ++
    "import Data.Version\n" ++
    "version :: Version; version = makeVersion " ++ show (versionBranch vers) ++ "\n" ++
    "getDataDir :: IO FilePath; getDataDir = return " ++ show dataDir ++ "\n" ++
    "getDataFileName :: FilePath -> IO FilePath; getDataFileName name = fmap (++ '/' : name) getDataDir\n"

-- Build in the current directory.
-- Returns the Cabal flag assignment that was used, so a following
-- install can use the same one.
build :: Env -> IO [(Name, Bool)]
build env = do
  (fs, cbl, ncbl@(Cabal sects)) <- loadCabal env
  let glob = getGlobal ncbl
      sectLib s@(Section "library"         _ _) | TgtLib `elem` targets env && isBuildable s = buildLib env glob s
      sectLib s@(Section "foreign-library" _ _) | TgtFor `elem` targets env && isBuildable s = buildForeignLib env glob s
      sectLib _ = return Nothing
      sectExe ll s@(Section "executable"   _ _) | TgtExe `elem` targets env && isBuildable s = void $ buildExe env glob s ll
      sectExe _ _ = return ()
      sectTst ll s@(Section "test-suite"   _ _) | TgtTst `elem` targets env && isBuildable s = buildExe env glob s ll >>= cmd env
      sectTst _ _ = return ()
      sects' = addMissing sects
  message env 3 $ "Unnormalized Cabal file:\n" ++ show cbl
  message env 2 $ "Normalized Cabal file:\n" ++ show ncbl
  -- Build libs first, then exes
  localLibs <- catMaybes <$> mapM sectLib sects'
  mapM_ (sectExe localLibs) sects'
  mapM_ (sectTst localLibs) sects'
  return fs

-- Read, parse, and normalize the Cabal file in the current directory.
-- Returns the flag assignment used, the parsed file, and the normalized file.
loadCabal :: Env -> IO ([(Name, Bool)], Cabal, Cabal)
loadCabal env = do
  fn <- findCabalFile env
  rfile <- readFile fn
  let comp = backendNameVers (backend env)
      cbl = parseCabal fn rfile
      norm fs = normalizeAndPatch env FlagInfo { os = I.os, arch = I.arch, flags = fs, impl = comp } cbl
  fs <- resolveFlags env cbl norm
  return (fs, cbl, norm fs)

-- Max number of flag assignments to try.
maxFlagTries :: Int
maxFlagTries = 64

-- Pick an assignment for the Cabal flags.
-- Flags given by the user (-f) and flags declared 'manual: True' are fixed.
-- The other flags start out with their default value, but if that leaves
-- some dependency unavailable we try negating them, as Cabal does.
-- Assignments with few negated flags are tried first.
-- If no assignment works we use the defaults, and the build will report the problem.
-- NOTE: This only checks if the packages are available, version ranges are ignored.
resolveFlags :: Env -> Cabal -> ([(Name, Bool)] -> Cabal) -> IO [(Name, Bool)]
resolveFlags env cbl norm = do
  let user = [ (map toLower n, b) | (n, b) <- eflags env ]
      free = [ d | d <- flagDecls cbl, not (flagManual d), isNothing (lookup (flagName d) user) ]
      assign flips = user ++ [ (n, (n `elem` flips) /= b) | FlagDecl n b _ <- free ]
      cands = take maxFlagTries $ concatMap (`combinations` map flagName free) [1 .. length free]
  if null free then
    return user
   else do
    cache <- newIORef []
    let avail pkg = do
          c <- readIORef cache
          case lookup pkg c of
            Just b -> return b
            Nothing -> do
              b <- isDepAvailable env pkg
              modifyIORef cache ((pkg, b) :)
              return b
        missing flips = filterM (fmap not . avail) $ neededDeps env $ norm $ assign flips
        try [] = return Nothing
        try (flips:rest) = do
          m <- missing flips
          message env 1 $ "Trying flags " ++ showFlags (assign flips) ++ ", unavailable: " ++ unwords m
          if null m then return (Just flips) else try rest
    m0 <- missing []
    if null m0 then
      return (assign [])
     else do
      r <- try cands
      case r of
        Nothing -> return (assign [])
        Just flips -> do
          message env 0 $ "Unavailable dependencies: " ++ unwords m0 ++
                          ", using flags " ++ showFlags [ nb | nb@(n, _) <- assign flips, n `elem` flips ]
          return (assign flips)

showFlags :: [(Name, Bool)] -> String
showFlags = unwords . map (\ (n, b) -> (if b then '+' else '-') : n)

-- All ways to pick k elements, in order.
combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations k (x:xs) = map (x:) (combinations (k-1) xs) ++ combinations k xs

-- The packages needed to build the wanted targets.
neededDeps :: Env -> Cabal -> [PackageName]
neededDeps env (Cabal sects) =
  nub [ p | s@(Section t _ flds) <- addMissing sects, Just tgt <- [lookup t sectTargets], tgt `elem` targets env,
            isBuildable s, p <- getBuildDependsPkg flds, p `notElem` locals ]
  where locals = [ n | Section "library" n _ <- sects ]
        sectTargets = [("library", TgtLib), ("foreign-library", TgtFor), ("executable", TgtExe), ("test-suite", TgtTst)]

-- Can the dependency be satisfied?  Either it is installed, or,
-- for a recursive build, we know where to get it.
isDepAvailable :: Env -> PackageName -> IO Bool
isDepAvailable env pkg = do
  merr <- doesPkgExist (backend env) env pkg
  case merr of
    Nothing -> return True
    Just _ | recursive env -> any ((== pkg) . stName) <$> getPackageList env
           | otherwise     -> return False

isBuildable :: Section -> Bool
isBuildable (Section _ _ flds) = getFieldBool True flds "buildable"

buildExe :: Env -> Section -> Section -> [Name] -> IO FilePath
buildExe env glob@(Section _ _ sglob) sect@(Section _ name flds) localLibs = do
  message env 0 $ "Building executable " ++ name
  createPathFile env glob
  let deps = getBuildDepends flds
      pkgs = [ p | (p, _, _) <- deps, p `notElem` localLibs ]
      vers =  getVersion sglob "version"
      sect' = hackLocalLibs env localLibs vers sect
  mapM_ (checkDep env) pkgs
  buildPkgExe (backend env) env glob sect'

-- Remove dependencies on locally built libraries and add them
-- as preloads of the mhs-options.
hackLocalLibs :: Env -> [Name] -> Version -> Section -> Section
hackLocalLibs env locals vers (Section stype sname flds) =
  Section stype sname $ addLocals $ map removeLocals flds
  where removeLocals (Field "build-depends" (VPkgs ps)) =
          Field "build-depends" $ VPkgs $ filter (\ (n, _, _) -> n `notElem` locals) ps
        removeLocals f = f
        addLocals fs =
          let mhso = "mhs-options"
              mfs = getFieldStrings fs [] mhso
              mfs' = VItems (map ("-p" ++) localFiles ++ mfs)
          in  replField mhso mfs' fs
        localFiles = map (\ n -> distDir env ++ "/" ++  n ++ "-" ++ showVersion vers ++ ".pkg") locals

buildLib :: Env -> Section -> Section -> IO (Maybe Name)
buildLib env glob sect@(Section _ name flds) = do
  message env 0 $ "Building library " ++ name
  createPathFile env glob
  let pkgs = getBuildDependsPkg flds
  mapM_ (checkDep env) pkgs
  buildPkgLib (backend env) env glob sect
  return (Just name)

buildForeignLib :: Env -> Section -> Section -> IO (Maybe Name)
buildForeignLib env glob sect@(Section _ name flds) = do
  message env 0 $ "Building foreign-library " ++ name
  createPathFile env glob
  let pkgs = getBuildDependsPkg flds
  mapM_ (checkDep env) pkgs
  buildPkgForLib (backend env) env glob sect
  return (Just name)

checkDep :: Env -> PackageName -> IO ()
checkDep env pkg = do
  let bend = backend env
  merr <- doesPkgExist bend env pkg
  case merr of
    Nothing -> return ()
    Just msg ->
      if recursive env then do
        let env' = env { depth = depth env + 1 }
        preserveCurrentDirectory $
          cmdInstallLib env' [pkg]
        message env 0 "Return to building target"
      else
        error $ "dependency not installed: " ++ pkg ++ "\n" ++ msg

-- If there is no section, except the global one, then just make a
-- library section.
addMissing :: [Section] -> [Section]
addMissing [glb@(Section "global" _ flds)] = [glb, Section "library" (getFieldString flds "name") flds]
addMissing sects = sects

-----------------------------------------

decodeGit :: (Env -> [String] -> IO ()) -> Env -> [String] -> IO ()
decodeGit io env (arg:args) | repo@(Just _) <- stripPrefix "--git=" arg = decodeGit io (env{ gitRepo = repo }) args
decodeGit io env (arg:args) |  ref@(Just _) <- stripPrefix "--git-ref=" arg = decodeGit io (env{ gitRef = ref }) args
decodeGit io env (arg:args) |  dir@(Just _) <- stripPrefix "--dir=" arg = decodeGit io (env{ subDir  = dir  }) args
decodeGit io env args = io env args

cmdInstall :: Env -> [String] -> IO ()
cmdInstall env args = do
  -- The will build and change current directory
  fs <- buildCmd env args
  -- Use the flag assignment from the build, so the install agrees with it.
  install env{ eflags = fs }

cmdInstallLib :: Env -> [String] -> IO ()
cmdInstallLib env args = cmdInstall env{ targets = [TgtLib] } args

install :: Env -> IO ()
install env = do
  (_, cbl, ncbl@(Cabal sects)) <- loadCabal env
  let glob = getGlobal ncbl
      sect s@(Section "executable" _ _) | TgtExe `elem` targets env && isBuildable s = installExe env glob s
      sect s@(Section "library"    _ _) | TgtLib `elem` targets env && isBuildable s = installLib env glob s
      sect _ = return ()
  message env 3 $ "Unnormalized Cabal file:\n" ++ show cbl
  message env 2 $ "Normalized Cabal file:\n" ++ show ncbl
  installDataFiles env glob
  mapM_ sect $ addMissing sects

installExe :: Env -> Section -> Section -> IO ()
installExe env glob sect@(Section _ name _) = do
  message env 0 $ "Installing executable " ++ name
  installIncludeFiles env glob sect
  installCFiles env glob sect
  installJSFiles env glob sect
  installPkgExe (backend env) env glob sect

installLib :: Env -> Section -> Section -> IO ()
installLib env glob sect@(Section _ name _) = do
  message env 0 $ "Installing library " ++ name
  installIncludeFiles env glob sect
  installCFiles env glob sect
  installJSFiles env glob sect
  installPkgLib (backend env) env glob sect

installDataFiles :: Env -> Section -> IO ()
installDataFiles env glob@(Section _ _ flds) = do
  let datas   = getFieldStrings flds [] "data-files"
      dataDir = fromMaybe "." (getFieldStringM flds "data-dir")
      installDataPrefix = makeDataPrefix env glob
      installDataDir    = installDataPrefix </> "data"
  files <- matchFiles dataDir datas
  case files of
    [] -> return ()
    _ -> do
      message env 1 $ "Installing data files " ++ unwords files
      mkdir env installDataDir
      copyFiles env dataDir files installDataDir

installIncludeFiles :: Env -> Section -> Section -> IO ()
installIncludeFiles env glob (Section _ _ flds) = do
  let incs = getFieldStrings flds [] "install-includes"
      dataPrefix = makeDataPrefix env glob
      incDir  = dataPrefix </> "include"
      inc = head $ getFieldStrings flds ["."] "include-dirs" -- XXX search all dirs
  files <- matchFiles inc incs
  case files of
    [] -> return ()
    _ -> do
      message env 1 $ "Installing include files " ++ unwords files
      mkdir env incDir
      copyFiles env inc files incDir

-- js-sources are copied to the jsbits directory of the package,
-- mhs embeds them in the output for targets that support it (e.g., emscripten).
installJSFiles :: Env -> Section -> Section -> IO ()
installJSFiles env glob (Section _ _ flds) = do
  let js = getFieldStrings flds [] "js-sources"
      dataPrefix = makeDataPrefix env glob
      jsDir  = dataPrefix </> "jsbits"
  case js of
    [] -> return ()
    files -> do
      message env 1 $ "Installing JavaScript files " ++ unwords files
      mkdir env jsDir
      mapM_ (\ f -> cp env f jsDir) files

installCFiles :: Env -> Section -> Section -> IO ()
installCFiles env glob (Section _ _ flds) = do
  let cs = getFieldStrings flds [] "c-sources"
      dataPrefix = makeDataPrefix env glob
      cDir  = dataPrefix </> "cbits"
  case cs of
    [] -> return ()
    files -> do
      message env 1 $ "Installing C files " ++ unwords files
      mkdir env cDir
      mapM_ (\ f -> cp env f cDir) files

-----------------------------------------

cmdHelp :: Env -> [String] -> IO ()
cmdHelp _ _ = putStrLn "\
  \Available commands:\n\
  \  mcabal [FLAGS] build [--git=URL [--gitRef=REF] [--dir=DIR]] [PKG]    build in current directory, or the package PKG\n\
  \  mcabal [FLAGS] test                                                  build and run tests in current directory\n\
  \  mcabal [FLAGS] clean                                                 clean in the current directory\n\
  \  mcabal [FLAGS] fetch [--git=URL [--dir=DIR]] PKG                     fetch files for package PKG\n\
  \  mcabal [FLAGS] help                                                  show this message\n\
  \  mcabal [FLAGS] install [--git=URL [--dir=DIR]] [PKG]                 build and install in current directory, or the package PKG\n\
  \  mcabal [FLAGS] parse FILE                                            just parse a Cabal file (for debugging)\n\
  \  mcabal [FLAGS] update                                                retrieve new set of consistent packages from Stackage\n\
  \\n\
  \Flags:\n\
  \  --version                     show version\n\
  \  -fFLAGS                       set cabal flags\n\
  \  -v                            be more verbose (can be repeated)\n\
  \  -q                            be quiet\n\
  \  -r                            do recursive installs for missing packages\n\
  \  --ghc                         compile using ghc\n\
  \  --mhs                         compile using mhs (default)\n\
  \  --git=URL                     fetch from the Git repo instead of hackage\n\
  \  --dry-run                     do NOT execute the commands, just print\n\
  \  --no-nightly                  use latest versioned snapshot from stackage instead of nightly\n\
  \  --options=OPTIONS             set compiler options\n\
  \  --install=DIR                 set the installation directory\n\
  \\n\
  \If no directory is given, installs go to $CABALDIR if set, otherwise $HOME/.mcabal.\n\
  \"

-----------------------------------------

cmdClean :: Env -> [String] -> IO ()
cmdClean env _ = rmrf env (distDir env)

-----------------------------------------

cmdParse :: Env -> [String] -> IO ()
cmdParse env [fn] = do
  rfile <- readFile fn
  let comp = backendNameVers (backend env)
  let cbl = parseCabal fn rfile
      info = FlagInfo { os = I.os, arch = I.arch, flags = eflags env, impl = comp }
      ncbl = normalizeAndPatch env info cbl
  putStrLn "Unnormalized:"
  putStrLn $ showCabal cbl
  putStrLn "Normalized:"
  putStrLn $ showCabal ncbl
cmdParse _ _ = error "cmdParse"

normalizeAndPatch :: Env -> FlagInfo -> Cabal -> Cabal
normalizeAndPatch env flags = patchDepends (backend env) env . normalize flags
