module MicroCabal.Env(
  Env(..),
  Target(..),
  Backend(..),
  backendNameVers,
  PackageName,
  message,
  pathModuleDir,
  ) where
import MicroCabal.Cabal
import MicroCabal.StackageList(PackageName)

data Env = Env {
  instDir    :: FilePath,           -- where to install, default is $HOME/.mcabal
  distDir    :: FilePath,           -- where to build, default is dist-mcabal
  pkgPath    :: Maybe String,       -- package lookup path
  verbose    :: Int,                -- how chatty, default is 0, -1=say nothing, 0=minimal messages, 1=debug info
  depth      :: Int,                -- nesting depth for recursive builds, default is 0
  recursive  :: Bool,               -- do recursive builds, default is False
  dryRun     :: Bool,               -- don't execute commands
  useNightly :: Bool,               -- use nightly snapshot instead of latest LTS version
  eflags     :: [(String, Bool)],   -- Cabal flags
  backend    :: Backend,            -- which compiler to use, default is MHS
  targets    :: [Target],           -- only build/install these
  gitRepo    :: Maybe String,       -- use git repo for package
  gitRef     :: Maybe String,       -- use git ref when cloning 'gitRepo'
  subDir     :: Maybe String,       -- subdirectory of git repo
  compOptions:: [String]            -- extra compiler options
  }
  deriving (Show)

data Target = TgtLib | TgtFor | TgtExe | TgtTst
  deriving (Eq, Show)

data Backend = Backend {
  compilerName   :: String,                                 -- just the name, e.g., "ghc", "mhs"
  compilerVersion:: Version,                                -- numeric version, e.g., makeVersion [9,8,2]
  compiler       :: String,                                 -- name&version, e.g., "ghc-9.8.2"
  compilerExe    :: String,                                 -- name of binary
  doesPkgExist   :: Env -> PackageName -> IO (Maybe String), -- is the package available in the database?
                                                            -- Nothing if it is, otherwise an error message
  patchDepends   :: Env -> Cabal -> Cabal,                  -- patch dependencies
  patchName      :: Env -> (Name, Version) -> (Name, Version), -- patch package name
  buildPkgExe    :: Env -> Section -> Section -> IO FilePath,  -- build executable the current directory
  buildPkgLib    :: Env -> Section -> Section -> IO (),     -- build the package in the current directory
  buildPkgForLib :: Env -> Section -> Section -> IO (),     -- build the foreign-library in the current directory
  installPkgExe  :: Env -> Section -> Section -> IO (),     -- install the package from the current directory
  installPkgLib  :: Env -> Section -> Section -> IO ()      -- install the package from the current directory
  }

instance Show Backend where
  show b = "Backend-" ++ compiler b

backendNameVers :: Backend -> (String, Version)
backendNameVers b = (compilerName b, compilerVersion b)

message :: Env -> Int -> String -> IO ()
message env level msg | verbose env >= level = putStrLn $ "mcabal: " ++ replicate (2 * depth env) ' ' ++ msg
                      | otherwise = return ()

pathModuleDir :: Env -> FilePath
pathModuleDir env = distDir env ++ "/" ++ "autogen"
