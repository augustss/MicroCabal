module MicroCabal.Parse(
  parseCabal,
  parseYAML,
  parseSnapshots,
  ) where
import Control.Applicative
import Control.Monad
import Data.Char
import Data.List
import Data.Maybe
import Data.Version
import Text.ParserComb
import MicroCabal.Cabal
import MicroCabal.YAML
--import Debug.Trace

parseCabal :: FilePath -> String -> Cabal
parseCabal fn rfile = runP pCabalTop fn $ dropCabalComments rfile

parseYAML :: FilePath -> String -> YAMLValue
parseYAML fn s =
  case parseYaml s of
    Left e -> error $ "YAML parse failed " ++ show fn ++ ": " ++ e
    Right y -> y

parseSnapshots :: FilePath -> String -> [(String, String)]
parseSnapshots fn rfile = runP pSnapshotsTop fn rfile

runP :: P a -> FilePath -> String -> a
runP prsr fn file =
  case runPrsr prsr (initLexState (preLex file)) of
    Left (LastFail n ts msgs) -> error $ "\n" ++
      "  found:    " ++ (map show ts ++ ["EOF"]) !! 0 ++ "\n" ++
      "  expected: " ++ unwords (nub msgs) ++ "\n" ++
--      "  n=" ++ show n ++ "\n" ++
      "  file: " ++ show fn ++ "\n" ++
      "  line: " ++ show (1 + length (filter (== '\n') (take (length file - n) file))) ++ "\n" ++
      "  at: " ++ show (take 100 (drop (length file - n) file))
    Right (a:_) -> a
    Right []    -> undefined -- impossible

-- Fixup of '\r' and '\t'
preLex :: [Char] -> [Char]
preLex = loop 0
  where
    loop :: Int -> [Char] -> [Char]
    loop _ [] = []
    loop _ ('\n':cs) = '\n' : loop 0     cs
    loop _ ('\r':cs) =        loop 0     cs
    loop n ('\t':cs) = replicate k ' ' ++ loop 0 cs
         where k = 8 - n `rem` 8
    loop n (c:cs)    = c    : loop (n+1) cs

------------------------------

type P a = Prsr LexState Char a

data Layout = Indent Int Int | Brace
  deriving (Show)

data LexState = LS Int [Layout] [Char]
  deriving (Show)

initLexState :: [Char] -> LexState
initLexState cs = LS 0 [] cs

end :: Char
end = '\EOT'
fieldSep :: Char
fieldSep = '\FS'

hasBrace :: [Layout] -> Bool
hasBrace = any isBrace
  where isBrace Brace = True
        isBrace _     = False

instance TokenMachine LexState Char where
--  tmNextToken ls | trace ("tmNextToken: " ++ show ls) False = undefined
  tmNextToken ls@(LS _ [] []) = (end, ls)         -- ugly hack
  tmNextToken (LS i (Indent _ _ : ks) []) = (fieldSep, LS i ks [])
  tmNextToken ls@(LS _ (Brace : _) []) = (end, ls)
  tmNextToken (LS i [] (c:cs)) | c == '\n' = (c, LS     0 [] cs)
                               | otherwise = (c, LS (i+1) [] cs)
  tmNextToken (LS i kks@(Brace : _) (c:cs)) | c == '\n' = (c, LS     0 kks cs)
                                            | otherwise = (c, LS (i+1) kks cs)
  tmNextToken (LS i kks@(Indent k d : ks) (c:cs))
    | c == '{'                = (c, LS (i+1) (Indent k (d+1) : ks) cs)
    | c == '}' && d > 0       = (c, LS (i+1) (Indent k (d-1) : ks) cs)
    | c == '}' && hasBrace ks = (fieldSep, LS i ks (c:cs))
    | c /= '\n'               = (c, LS (i+1) kks cs)
    | otherwise =
      case skipEmpty cs of
        Just cs' -> tmNextToken (LS i kks cs')
        _ ->
          let lead 0     _             = ('\n', LS 0 kks cs)              -- There are at least k leading spaces
              lead j (x:xs) | x == ' ' = lead (j-1) xs                    -- Count spaces
              lead _     _             = (fieldSep, LS 0 ks (c:cs))       -- Fewer than k spaces.  Generate FS, pop, and try again.
          in  lead (k+1) cs
  tmRawTokens (LS _ _ cs) = cs

skipEmpty :: String -> Maybe String
skipEmpty s =
  case dropWhile (== ' ') s of
    cs@('\n':_) -> Just cs
    _ -> Nothing

getColumn :: P Int
getColumn = (\ (LS i _ _) -> i) <$> getTokenState

pushIndent :: Int -> P ()
pushIndent k = mapTokenState (\ (LS i ks cs) -> LS i (Indent k 0 : ks) cs)

pushBrace :: P ()
pushBrace = mapTokenState (\ (LS i ks cs) -> LS i (Brace : ks) cs)

popLayout :: P ()
popLayout = mapTokenState (\ (LS i ks cs) -> LS i (drop 1 ks) cs)

lower :: String -> String
lower = map toLower

-- Change lines with first non-space being '--' into just a newline
-- Remove '--MCABAL'.  This is because cabal does not allow conditionals
-- for the global section, and mhs needs that.
dropCabalComments :: String -> String
dropCabalComments = unlines . map cmt . lines
  where
    cmt ('-':'-':'M':'C':'A':'B':'A':'L':cs) = cmt cs
    cmt s | take 2 (dropWhile (== ' ') s) == "--" = ""
          | "--NOT_MHS" `isSuffixOf` s = ""
          | otherwise = s

satisfySome :: String -> (Char -> Bool) -> P [Char]
satisfySome msg p = (:) <$> satisfy msg p <*> satisfyMany p

----------------------------------------------------------------

pCabalTop :: P Cabal
pCabalTop = pCabal <* pWhite <* pChar end

pCabal :: P Cabal
pCabal = Cabal <$> ((:) <$> (Section "global" "" <$> emany pField) <*> emany pSection)

pColon :: P ()
pColon = pWhite <* pChar ':'

pWhite :: P ()
pWhite = () <$ satisfyMany (\ c -> c == ' '  || c == '\n')

pChar :: Char -> P ()
pChar c = () <$ satisfy (show c) (c ==)

pFieldSep :: P ()
pFieldSep = pWhite *> pChar fieldSep

pNewLine :: P ()
pNewLine = pChar '\n'

pDot :: P ()
pDot = pChar '.'

pSpaces :: P ()
pSpaces = () <$ satisfyMany (== ' ')

pIdent :: P String
pIdent = do
  c <- satisfy "ident" isAlpha_
  cs <- satisfyMany isIdent
  pure (c:cs)

pKeyWordNC :: String -> P String
pKeyWordNC s = do
  pSpaces
  i <- pIdent
  guard (s == lower i)
  pure s

isIdent :: Char -> Bool
isIdent c = isAlphaNum c || c == '-' || c == '_' || c == '\'' || c == '.'

isAlpha_ :: Char -> Bool
isAlpha_ c = isAlpha c || c == '_'

pNumber :: P Int
pNumber = read <$> satisfySome "0..9" isDigit

pParens :: P a -> P a
pParens p = pStr "(" *> p <* pStr ")"

pVersion :: P Version
pVersion = pSpaces *> (makeVersion <$> esepBy1 pNumber pDot)

-- A VersionRange can contain newlines.  I'm not sure where and how.
-- So, allow it around && and ||.  At least it works for containers.
pVersionRange :: P VersionRange
pVersionRange = pVOr
  where
    pVOr  = foldr1 VOr  <$> esepBy1 pVAnd (pStrW "||" <* pWhite)
    pVAnd = foldr1 VAnd <$> esepBy1 pVOp  (pStrW "&&" <* pWhite)
    pVOp  = (pVOper <*> (pSpaces *> pVersion))
        <|< pParens pVersionRange
        <|< (pStr "=="  *> pVEq)
        <|< (pStr "^>=" *> pVGEHat)
        <|< (VGE (makeVersion [0]) <$ pStr "-any")
        <|< (VLT (makeVersion [0]) <$ pStr "-none")
    pVEq  = (VEQSet <$> pVSet) <|< do
      v <- pVersion
      (VEQWild v <$ pStr ".*") <|< pure (VEQ v)
    pVSet = pSpaces *> pushBrace *> pChar '{' *> pCommaList pVersion <* pWhite <* pChar '}' <* popLayout
    pVGEHat = (VGEHat <$> pVersion) <|< (VGEHatSet <$> pVSet)

pVOper :: P (Version -> VersionRange)
pVOper = pSpaces *> choice [ VGT <$ pStr ">", VLT <$ pStr "<", VGE <$ pStr ">=", VLE <$ pStr "<="]

pStr :: String -> P ()
pStr s = pSpaces *> p s
  where p "" = pure ()
        p (c:cs) = pChar c *> p cs

pStrW :: String -> P ()
pStrW s = pWhite *> pStr s

pItem :: P Item
pItem = pWhite *> (pString <|< pWord)

-- A string in quotation marks.
pString :: P String
pString = do
  pChar '"'
  let achar = satisfy "char" (\ c -> c /= '\n' && c /= end && c /= fieldSep)
      loop r = do
        c <- achar
        if c == '"' then
          return $ reverse r
         else if c /= '\\' then
          loop (c:r)
         else do
          e <- achar
          let e' = fromMaybe e $ lookup e [('n', '\n'), ('t', '\t')] -- could have more
          loop (e' : r)
  loop []

pWord :: P Item
pWord = satisfySome "word" (\ c -> c `notElem` [' ', '\n', ',', end, fieldSep])

pSpaceItem :: P Item
pSpaceItem = pWhite *> (pString <|< pSpaceWord)

pSpaceWord :: P Item
pSpaceWord = satisfySome "word" (\ c -> c `notElem` [' ', '\n', end, fieldSep])

pComma :: P ()
pComma = pWhite *> pChar ','

pCommaList :: P a -> P [a]
pCommaList p = (pStrW "," *> esepBy1 p pComma)
  <|< pCommaList' p

pCommaList' :: P a -> P [a]
pCommaList' p = esepBy p pComma <* eoptional (pStr ",")

pOptCommaList :: P a -> P [a]
pOptCommaList p =
    (pStrW "," *> pCommaList' p)   -- it starts with a ',', so it must be comma separated
  <|< esepBy p' pWhite
  where
    -- sometimes (kan-extensions.cabal) there is a spurious comma,
    -- so allow that
    p' = p <* eoptional (pStrW ",")

pVSpace :: P Value
pVSpace = VItems <$> esepBy pSpaceItem pWhite

pVOptComma :: P Value
pVOptComma = VItems <$> pOptCommaList pItem

pVLibs :: P Value
pVLibs = VPkgs <$> pOptCommaList pPkg

pPkg :: P (Item, [Item], Maybe VersionRange)
pPkg = (,,) <$> pNameW <*> (pSpaces *> pLibs) <*> optional pVersionRange
  where
    pLibs = do
      pColon
      ((:[]) <$> pNameW) <|< (pSpaces *> pushBrace *> pChar '{' *> pCommaList pName <* pWhite <* pChar '}' <* popLayout)
     <|<
      pure []
    pNameW = pWhite *> pIdent

pField :: P Field
pField = do
  pWhite
  col <- getColumn
  fn <- lower <$> pFieldName
--  traceM ("pFieldName fn=" ++ show fn)
  if fn == "if" then do
    cnd <- pCond
    thn <- pIfBody col
    -- some number of elif
    elifs <- emany $ do
      pWhite
      ecol <- getColumn
      _ <- pKeyWordNC "elif"
      cc <- pCond
      tt <- pIfBody (min col ecol)
      pure (cc, tt)
    els <- do
      pWhite
      ecol <- getColumn
      _ <- pKeyWordNC "else"
      pElseBody (min col ecol)
     <|<
      pure []
    let els' = foldr (\ (cc, tt) ee -> [If cc tt ee]) els elifs
    pure $ If cnd thn els'
   else do
    pushIndent col
    pColon
--    traceM $ "parser " ++ fn
    let p = getParser fn
    v <- p
    pFieldSep
--    traceM ("pField v=" ++ show v)
    pure $ Field fn v

pBracedFields :: P [Field]
pBracedFields = pWhite *> pushBrace *> pChar '{' *> emany pField <* pWhite <* pChar '}' <* popLayout

pIfBody :: Int -> P [Field]
pIfBody col =
      pBracedFields
  <|< (pushIndent col *> pSpaces *> ((pNewLine *> emany pField <* pFieldSep) <|< ([] <$ pChar fieldSep)))

pElseBody :: Int -> P [Field]
pElseBody col =
      pBracedFields
  <|< (pushIndent col *> emany pField <* pFieldSep)

pCond :: P Cond
pCond = pCor
  where
    pCor  = foldr1 Cor  <$> esepBy1 pCand (pStr "||")
    pCand = foldr1 Cand <$> esepBy1 pCnot (pStr "&&")
    pCnot = (Cnot <$> (pStr "!" *> pCnot)) <|> pCOp
    pCOp  = (CBool <$> pBool)
        <|< (pKeyWordNC "arch" *> pParens (Carch <$> pName))
        <|< (pKeyWordNC "flag" *> pParens (Cflag <$> pName))
        <|< (pKeyWordNC "impl" *> pParens (Cimpl <$> pName <*> optional pVersionRange))
        <|< (pKeyWordNC "os"   *> pParens (Cos   <$> pName))
        <|< pParens pCond

pFreeText' :: P String
pFreeText' = do
  txt <- pBracedFreeText <|< satisfyMany (\ c -> c /= end && c /= fieldSep)
  let dot "." = ""  -- Single '.' used to make an empty line
      dot s   = s
  pure $ unlines . map (dot . dropWhile (== ' ')) . lines $ txt

pBracedFreeText :: P String
pBracedFreeText = do
  pWhite
  pushBrace
  pChar '{'
  txt <- go (0 :: Int) []
  popLayout
  pWhite
  c <- nextToken
  guard (c == fieldSep || c == end)
  pure txt
  where
    go :: Int -> [String] -> P String
    go d acc = do
      s <- satisfyMany (\ c -> c /= '{' && c /= '}' && c /= end)
      c <- satisfy "'}'" (/= end)
      case c of
        '{' -> go (d + 1) ("{" : s : acc)
        '}' | d == 0    -> pure (concat (reverse (s : acc)))
            | otherwise -> go (d - 1) ("}" : s : acc)
        _   -> undefined -- impossible

pFreeText :: P Value
pFreeText = VItem <$> pFreeText'

pFreeTextX :: P Value
pFreeTextX = VXItem <$> pFreeText'

pFieldName :: P FieldName
pFieldName = pIdent

pName :: P Name
pName = pSpaces *> pIdent

pFields :: P [Field]
pFields = pBracedFields <|< (pSpaces *> pNewLine *> emany pField)

-- Skip initial NL
pBoolNL :: P Bool
pBoolNL = many pNewLine *> pBool

pBool :: P Bool
pBool = (False <$ pKeyWordNC "false") <|< (True <$ pKeyWordNC "true")

pSection :: P Section
pSection = pWhite *> (
      Section <$> pKeyWordNC "common"            <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "library"           <*>  libName <*> pFields
  <|< Section <$> pKeyWordNC "foreign-library"   <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "executable"        <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "source-repository" <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "flag"              <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "test-suite"        <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "benchmark"         <*>    pName <*> pFields
  <|< Section <$> pKeyWordNC "custom-setup"      <*>  pure "" <*> pFields
  )
  where libName = pName <|< pure ""

getParser :: FieldName -> P Value
getParser f =
  if "x-" `isPrefixOf` f then pFreeTextX else
  fromMaybe (error $ "Unknown field: " ++ f) $ lookup f parsers

parsers :: [(FieldName, P Value)]
parsers =
  [ "asm-options"                    # pVSpace
  , "asm-sources"                    # pVOptComma
  , "autogen-includes"               # pVOptComma
  , "autogen-modules"                # pVOptComma
  , "build-depends"                  # pVLibs
  , "build-tool-depends"             # pVLibs  -- ??? pVComma -- XXX
  , "build-tools"                    # pVLibs -- XXX
  , "buildable"                      # (VBool <$> pBoolNL)
  , "c-sources"                      # pVOptComma
  , "cc-options"                     # pVSpace
  , "cmm-sources"                    # pVOptComma
  , "cmm-options"                    # pVSpace
  , "code-generators"                # pVOptComma
  , "cpp-options"                    # pVSpace
  , "cxx-options"                    # pVSpace
  , "cxx-sources"                    # pVOptComma
  , "default-extensions"             # pVOptComma
  , "default-language"               # (VItem <$> pItem)
  , "exposed-modules"                # pVOptComma
  , "reexported-modules"             # pVOptComma
  , "exposed"                        # (VBool <$> pBoolNL)
  , "extensions"                     # pVOptComma
  , "extra-bundled-libraries"        # pVOptComma
  , "extra-dynamic-library-flavours" # pVOptComma
  , "extra-framework-dirs"           # pVOptComma
  , "extra-ghci-libraries"           # pVOptComma
  , "extra-lib-dirs"                 # pVOptComma
  , "extra-lib-dirs-static"          # pVOptComma
  , "extra-libraries"                # pVOptComma
  , "frameworks"                     # pVOptComma
  , "ghc-options"                    # pVSpace
  , "ghc-prof-options"               # pVSpace
  , "ghc-shared-options"             # pVSpace
  , "ghcjs-options"                  # pVSpace
  , "ghcjs-prof-options"             # pVSpace
  , "ghcjs-shared-options"           # pVSpace
  , "hs-source-dirs"                 # pVOptComma
  , "import"                         # pVOptComma
  , "include-dirs"                   # pVOptComma
  , "includes"                       # pVOptComma
  , "install-includes"               # pVOptComma
  , "js-sources"                     # pVOptComma
  , "ld-options"                     # pVSpace
  , "mhs-options"                    # pVSpace
  , "mixins"                         # pFreeTextX -- XXX
  , "nhc98-options"                  # pVSpace
  , "other-extensions"               # pVOptComma
  , "other-languages"                # pVOptComma
  , "other-modules"                  # pVOptComma
  , "pkgconfig-depends"              # pFreeTextX
  , "setup-depends"                  # pVLibs
  , "virtual-modules"                # pVOptComma
  --- library fields
  , "visibility"                     # (VItem <$> pItem)
  --- foreign-library fields
  , "type"                           # (VItem <$> pItem)
  --- package fields
  , "author"                         # pFreeText
  , "bug-reports"                    # (VItem <$> pItem)
  , "build-type"                     # (VItem <$> pItem)
  , "cabal-version"                  # pFreeText -- (VRange <$> pVersionRange)
  , "category"                       # pFreeText
  , "copyright"                      # pFreeText
  , "data-dir"                       # (VItem <$> pItem)
  , "data-files"                     # pVOptComma
  , "description"                    # pFreeText
  , "extra-doc-files"                # pVOptComma
  , "extra-source-files"             # pVOptComma
  , "extra-tmp-files"                # pVOptComma
  , "homepage"                       # pFreeTextX
  , "license"                        # pFreeText
  , "license-file"                   # pVOptComma
  , "license-files"                  # pVOptComma
  , "maintainer"                     # pFreeText
  , "name"                           # (VItem <$> pItem)
  , "package-url"                    # (VItem <$> pItem)
  , "stability"                      # pFreeText
  , "synopsis"                       # pFreeTextX
  , "tested-with"                    # pVLibs
  , "version"                        # (VVersion <$> pVersion)
  -- test suite fields
  , "main-is"                        # (VItem <$> pItem)
  , "test-module"                    # (VItem <$> pItem)
  -- source-repository fields
  , "location"                       # (VItem <$> pItem)
  , "module"                         # (VItem <$> pItem)
  , "branch"                         # (VItem <$> pItem)
  , "tag"                            # (VItem <$> pItem)
  , "subdir"                         # (VItem <$> pItem)
  -- flag fields
  , "manual"                         # (VBool <$> pBoolNL)
  , "default"                        # (VBool <$> pBoolNL)
  ]
  where ( # ) = (,)
  -- XXX use local fixity


----------------------------------------------------------------------

type Snapshot = (String, String)

pSnapshotsTop :: P [Snapshot]
pSnapshotsTop = pSnapshots <* pWhite <* pChar end

pSnapshots :: P [Snapshot]
pSnapshots = pWhite *> pChar '{' *> (esepBy pSnapshot (pWhite *> pChar ',')) <* pWhite <* pChar '}'

pSnapshot :: P Snapshot
pSnapshot = (,) <$> (pWhite *> pString) <*> (pWhite *> pChar ':' *> pWhite *> pString)
