module App where

import DEA
import Data.List
import Data.List.Split
import Data.Maybe
import Control.Monad
import Text.Read
import System.Console.Haskeline
import Control.Exception (try, IOException)




type Error = String

readInputLine :: String -> IO (Maybe String)
readInputLine prefix = runInputT defaultSettings (getInputLine prefix)

readInputChar :: String -> IO (Maybe Char)
readInputChar prefix = runInputT defaultSettings (getInputChar prefix)

showTransitions :: (Show q, Ord q, Show a, Ord a) => DEA q a -> String
showTransitions dea = header ++ concatMap renderRow rows
  where
    headerCells = ["Zustand (q)", "Symbol (a)", "Ziel (q')"]
    header = "|" ++ intercalate "|" (zipWith pad widths headerCells) ++ "|\n"

    rows = transitions dea

    markState q =
      (if accepting dea q then "!" else "")
        ++ (if q == initial dea then "*" else "")
        ++ show q

    rowCells (q, a, q') = [markState q, show a, markState q']
    allCells = headerCells : map rowCells rows

    widths = map (maximum . map length) (transpose allCells)

    pad w s = " " ++ replicate (w - length s) ' ' ++ s ++ " "
    renderRow t = "|" ++ intercalate "|" (zipWith pad widths (rowCells t)) ++ "|\n"


addTransitionByCmd :: (Read q, Ord q, Read a, Ord a) => String -> DEA q a -> Either Error (DEA q a)
addTransitionByCmd cmd dea =
  case parse3 cmd of
    Nothing -> Left errMsg
    Just (q, a, q') -> Right $ addTransition q a (Just q') dea
  where
    errMsg = "Das war nichts. Bitte versuche es noch einmal."
    parse3 s =
      case filter (not . null) (splitOn " " s) of
        [qTxt, aTxt, q'Txt] -> do
          q <- readMaybe qTxt
          a <- readMaybe aTxt
          q' <- readMaybe q'Txt
          return (q, a, q')
        _ -> Nothing

removeTransitionByCmd :: (Read q, Ord q, Read a, Ord a) => String -> DEA q a -> Either Error (DEA q a)
removeTransitionByCmd cmd dea =
  case parse2 cmd of
    Nothing -> Left errMsg
    Just (q, a) -> Right $ addTransition q a Nothing dea
  where
    errMsg = "Das war nichts. Bitte versuche es noch einmal."
    parse2 s =
      case filter (not . null) (splitOn " " s) of
        [qTxt, aTxt] -> do
          q <- readMaybe qTxt
          a <- readMaybe aTxt
          return (q, a)
        _ -> Nothing

toggleAcceptingByCmd :: (Read q, Eq q) => String -> DEA q a -> Either Error (DEA q a)
toggleAcceptingByCmd qTxt dea =
  case readMaybe (trim qTxt) of
    Nothing -> Left "Das war nichts. Bitte versuche es noch einmal."
    Just q ->
      Right $
        if accepting dea q
          then makeNotAccepting q dea
          else makeAccepting q dea


-- | Setzt den Anfangszustand anhand eines Konsolenbefehls.
--   Sonderfall: Neuer Zustand wird automatisch hinzugefügt.

setInitialByCmd :: (Read q, Eq q) => String -> DEA q a -> Either Error (DEA q a)
setInitialByCmd qTxt dea =
  case readMaybe (trim qTxt) of
    Nothing -> Left "Das war nichts. Bitte versuche es noch einmal."
    Just q -> Right $ setInitial q dea

-- | Testet, ob ein Wort vom DEA akzeptiert wird.
--   Sonderfälle:
--   - Wort nicht parsbar → Fehlermeldung
--   - Fehlender Übergang → Wort nicht akzeptiert
testWord :: (Ord q, Read a, Show a, Ord a) => String -> DEA q a -> String
testWord wordTxt dea =
  case parsedWord of
    Nothing -> "Das war nichts. Bitte versuche es noch einmal."
    Just w ->
      case run dea w of
        Just q | accepting dea q ->
          "Das Wort " ++ show w ++ " wird akzeptiert."
        _ ->
          "Das Wort " ++ show w ++ " wird nicht akzeptiert."
  where
    parsedWord = readMaybe (trim wordTxt)

    -- | Wandelt einen Übergang in einen Konsolenbefehl um.
transitionToCmd :: (Show q, Ord q, Show a, Ord a) => (q, a, q) -> String
transitionToCmd (q, a, q') = "+" ++ show q ++ " " ++ show a ++ " " ++ show q'

deaToCmds :: (Show q, Ord q, Show a, Ord a) => DEA q a -> [String]
deaToCmds dea =
  ["*" ++ show (initial dea)]
    ++ map transitionToCmd ts
    ++ map (('!' :) . show) acceptingStates
  where
    ts = transitions dea
    states = nub $ [initial dea] ++ [q | (q, _, _) <- ts] ++ [q' | (_, _, q') <- ts]
    acceptingStates = sort [q | q <- states, accepting dea q]

saveDEA :: (Show q, Ord q, Show a, Ord a) => String -> DEA q a -> IO ()
saveDEA filename dea = writeFile filename (unlines $ deaToCmds dea)
-- | Lädt einen DEA aus einer Datei.
--   Sonderfälle:
--   - Datei nicht lesbar → Fehlermeldung
--   - Datei leer → Fehlermeldung
--   - Fehlerhafter Befehl → Abbruch mit Fehler
loadDEA :: (Read q, Ord q, Read a, Ord a) => String -> IO (Either Error (DEA q a))
loadDEA filename = do
  contentE <- try (readFile filename) :: IO (Either IOException String)
  case contentE of
    Left _ ->
      return $ Left "Datei konnte nicht gelesen werden."
    Right content ->
      case filter (not . null) (lines content) of
        [] ->
          return $ Left "Der Anfangszustand-Befehl fehlt."
        (initCmd : rest) ->
          return $
            initCmdToDea initCmd >>= \dea0 ->
              foldM executeCmd dea0 rest

trim :: String -> String
trim = dropWhileEnd (== ' ') . dropWhile (== ' ')
  
initCmdToDea :: Read q => String -> Either Error (DEA q a)
initCmdToDea initCmd =
  case initCmd of
    ('*':initialQ) ->
      case readMaybe initialQ of
        Nothing -> Left $ "Anfangszustand \"" ++ initialQ ++ "\" ist nicht lesbar"
        Just q  -> Right (empty q)
    _ -> Left "Der Anfangszustand-Befehl fehlt."

executeCmd :: (Read q, Ord q, Read a, Ord a) => DEA q a -> String -> Either Error (DEA q a)
executeCmd dea cmd =
  case cmd of
    ('+':newTransition) -> addTransitionByCmd newTransition dea
    ('-':oldTransition) -> removeTransitionByCmd oldTransition dea
    ('!':qTxt) -> toggleAcceptingByCmd qTxt dea
    ('*':qTxt) -> setInitialByCmd qTxt dea

collapseErr :: a -> Either Error (a) -> IO (a)
collapseErr fallback = either (\err -> putStrLn err >> return fallback) return

mainDea :: (Read q, Show q, Ord q, Read a, Show a, Ord a) => DEA q a -> IO ()
mainDea dea = do
  putStr $ showTransitions dea
  putStrLn ""
  putStrLn "Befehle"
  putStrLn "  +q a q'     Transition hinzufügen"
  putStrLn "  -q a'       Transition entfernen"
  putStrLn "  !q          Zustand als akzeptierend markieren"
  putStrLn "  *q          Anfangszustand setzen"
  putStrLn "  ?wort       Wort testen"
  putStrLn "  w filename  Automat abspeichern"
  putStrLn "  l filename  Automat laden"
  putStrLn "  q           Hauptmenü"
  cmdTxt <- readInputLine "> "
  putStrLn ""
  case cmdTxt of
    Nothing -> restart
    Just cmd ->
      case cmd of 
        key:_ ->
          if key `elem` ['+', '-', '!', '*']
          then
            collapseErr dea (executeCmd dea cmd) >>= mainDea
          else
            case cmd of
              ('?':wordTxt) -> putStrLn (testWord wordTxt dea) >> restart
              ('w':' ':filename) -> saveDEA filename dea >> restart
              ('l':' ':filename) -> loadDEA filename >>= collapseErr dea >>= mainDea
              "q" -> return ()
              _ -> do
                putStrLn "Bitte beachte das Eingabeformat und versuche es noch einmal."
                restart
        _ -> restart
  where
    restart = mainDea dea

appMain :: IO ()
appMain = do
  putStrLn "Mit welchem Alphabet möchtest du arbeiten?"
  putStrLn "  1) Char: ['a'..'z']"
  putStrLn "  2) String: ['a'..'z']*"
  putStrLn "  3) Bool: [True, False]"
  putStrLn "  q) Beenden"
  cmdTxt <- readInputChar "> "
  case cmdTxt of
    Nothing -> appMain
    Just 'q' -> return ()
    Just cmd -> do
      case cmd of
        '1' -> mainDea (base :: DEA Int Char)
        '2' -> mainDea (base :: DEA Int String)
        '3' -> mainDea (base :: DEA Int Bool)
        _ -> return ()
      appMain
  where
    q's = [0..10]
    base = empty 0
