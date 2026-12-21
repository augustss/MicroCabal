module MicroCabal.Unix(
  cmd, tryCmd, cmdOut, tryCmdOut,
  mkdir,
  wget, URL(..), GitRef(..),
  gitClone,
  tarx,
  rmrf,
  cp, cpr,
  copyFiles,
  preserveCurrentDirectory,
  (</>),
  quoteArgs,
  ) where
import Control.Exception
import Data.Maybe
import System.Directory
import System.Environment
import System.Info(os)
import System.IO
import System.Process(callCommand)
import MicroCabal.Env

newtype URL = URL String

newtype GitRef = GitRef String

cmd :: Env -> String -> IO ()
cmd env s = do
  message env 1 $ "cmd: " ++ s
  if dryRun env then
    putStrLn s
   else
    callCommand s

tryCmd :: Env -> String -> IO Bool
tryCmd env s = catch (cmd env s >> return True) f
  where f :: SomeException -> IO Bool
        f _ = return False

cmdOut :: Env -> String -> IO String
cmdOut env s = withTmpFile $ \ fn -> do
  cmd env $ s ++ " >" ++ fn
  readFile fn

tryCmdOut :: Env -> String -> IO (Maybe String)
tryCmdOut env s = withTmpFile $ \ fn -> do
  b <- tryCmd env $ s ++ " >" ++ fn ++ " 2>/dev/null"
  if b then
    Just <$> readFile fn
   else
    return Nothing

-- Run an action with the name of a fresh temporary file.
-- The file is removed afterwards, also when the action fails.
withTmpFile :: (FilePath -> IO a) -> IO a
withTmpFile io = do
  (fn, h) <- tmpFile
  hClose h
  io fn `finally` removeFile fn

tmpFile :: IO (String, Handle)
tmpFile = do
  mtmp <- lookupEnv "TMPDIR"
  let tmp = fromMaybe "/tmp" mtmp
      tmplt = "mcabal.txt"
  res <- try $ openTempFile tmp tmplt
  case res :: Either SomeException (String, Handle) of
    Right x -> return x
    Left  _ -> openTempFile "." tmplt


---------

-- Create a directory path, don't complain if it exists.
mkdir :: Env -> String -> IO ()
mkdir env d = cmd env $ "mkdir -p " ++ d

-- Get a document, store it in a file.
wget :: Env -> URL -> FilePath -> IO ()
wget env (URL url) fn = do
  mw <- lookupEnv "MICROCABAL_USE_WGET"
  if isNothing mw then
    cmd env $ "curl -s -o" ++ fn ++ " " ++ url
   else
    cmd env $ "wget --quiet --output-document=" ++ fn ++ " " ++ url

-- Extract a tar file
tarx :: Env -> FilePath -> FilePath -> IO ()
tarx env dir file = cmd env $ "tar -C " ++ dir ++ " -x -f " ++ file

-- Recursively remove
rmrf :: Env -> FilePath -> IO ()
rmrf env fn = cmd env $ "rm -rf " ++ fn

-- Copy a file to a directory
cp :: Env -> FilePath -> FilePath -> IO ()
cp env s d = do
  cmd env $ "cp " ++ s ++ " " ++ d

-- Copy a file to a directory, delete first
cpr :: Env -> FilePath -> FilePath -> IO ()
cpr env s d = do
  cmd env $ "rm -f " ++ d
  cp env s d

copyFiles :: Env -> FilePath -> [FilePath] -> FilePath -> IO ()
copyFiles env src fns tgt = do
  cmd env $ "cd " ++ src ++ "; tar cf - " ++ unwords fns ++ " | (cd " ++ tgt ++ "; tar xf - )"

preserveCurrentDirectory :: IO a -> IO a
preserveCurrentDirectory io = do
  cwd <- getCurrentDirectory
  a <- io
  setCurrentDirectory cwd
  return a

gitClone :: Env -> FilePath -> URL -> Maybe GitRef -> IO ()
gitClone env dir (URL repo) (Just (GitRef ref)) =
  cmd env $ "git clone --depth 1 --branch " ++ ref ++ " --quiet " ++ repo ++ " " ++ dir
gitClone env dir (URL repo) Nothing =
  cmd env $ "git clone --depth 1 --quiet " ++ repo ++ " " ++ dir

-----

(</>) :: FilePath -> FilePath -> FilePath
x </> y = x ++ "/" ++ y

-----

-- Quote and join arguments
quoteArgs :: [String] -> String
quoteArgs = unwords . map quoteArg

-- Quote an argument for the platform shell.
quoteArg :: String -> String
quoteArg | isWindows = quoteWin
         | otherwise = quoteUnix

-- GHC says "mingw32", mhs says "mingw32" or "windows".
isWindows :: Bool
isWindows = os `elem` ["mingw32", "windows"]

quoteUnix :: String -> String
quoteUnix s = '\'' : concatMap esc s ++ "'"
  where
    esc '\'' = "'\\''"
    esc c    = [c]

quoteWin :: String -> String
quoteWin s = '"' : go 0 s
  where
    go n []       = replicate (2 * n) '\\' ++ "\""
    go n ('\\':r) = go (n + 1) r
    go n ('"':r)  = replicate (2 * n + 1) '\\' ++ '"' : go 0 r
    go n (c:r)    = replicate n '\\' ++ c : go 0 r
