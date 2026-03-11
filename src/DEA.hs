module DEA (
  DEA,
  empty,
  initial,
  setInitial,
  transition,
  addTransition,
  accepting,
  makeAccepting,
  makeNotAccepting,
  run,
  transitions
) where

import qualified Data.Map as Map
import Control.Monad
import Data.Maybe
import Data.List

data DEA q a = DEA {
  qs :: [q],
  as :: [a],
  q0 :: q,
  delta :: Map.Map (q, a) q,
  fq :: q -> Bool
}
-- | Erzeugt einen leeren DEA mit genau einem Zustand, der auch Anfangszustand ist.
--   Sonderfall: Der Automat hat keine Übergänge und keinen akzeptierenden Zustand.

empty :: q -> DEA q a
empty q =
  DEA
    { qs = [q],
      as = [],
      q0 = q,
      delta = Map.empty,
      fq = const False
    }
-- | Gibt den aktuellen Anfangszustand des DEA zurück.
initial :: DEA q a -> q
initial = q0

-- | Setzt einen neuen Anfangszustand.
--   Sonderfall: Existiert der Zustand noch nicht, wird er zur Zustandsmenge hinzugefügt.
setInitial :: Eq q => q -> DEA q a -> DEA q a
setInitial newQ dea =
  dea
    { qs = if newQ `elem` qs dea then qs dea else qs dea ++ [newQ],
      q0 = newQ
    }

transition :: (Ord q, Ord a) => DEA q a -> q -> a -> Maybe q
transition dea q a = Map.lookup (q, a) (delta dea)

-- | Fügt einen Übergang hinzu oder entfernt ihn.
--   Sonderfälle:
--   - Just q': Übergang wird gesetzt oder überschrieben
--   - Nothing: Übergang wird gelöscht, falls er existiert
addTransition :: (Ord q, Ord a) => q -> a -> Maybe q -> DEA q a -> DEA q a
addTransition from sym to dea =
  case to of
    Nothing ->
      dea
        { delta = Map.delete (from, sym) (delta dea)
        }
    Just toQ ->
      dea
        { qs = nub (qs dea ++ [from, toQ]),
          as = nub (as dea ++ [sym]),
          delta = Map.insert (from, sym) toQ (delta dea)
        }

accepting :: DEA q a -> q -> Bool
accepting dea q = fq dea q

makeAccepting :: Eq q => q -> DEA q a -> DEA q a
makeAccepting q dea =
  dea
    { fq = \x -> if x == q then True else fq dea x
    }


makeNotAccepting :: Eq q => q -> DEA q a -> DEA q a
makeNotAccepting q dea =
  dea
    { fq = \x -> if x == q then False else fq dea x
    }

 -- | Führt ein Wort auf dem Automaten aus.
--   Sonderfälle:
--   - Fehlender Übergang → Nothing
--   - Wort vollständig gelesen → Just Endzustand

run :: (Ord q, Ord a) => DEA q a -> [a] -> Maybe q
run dea word = foldM step (initial dea) word
  where
    step st sym = transition dea st sym

-- | Gibt alle existierenden Übergänge als sortierte Liste zurück.
--   Jeder Übergang ist ein Tupel (Startzustand, Symbol, Zielzustand).

transitions :: (Ord q, Ord a) => DEA q a -> [(q, a, q)]
transitions dea =
  sort
    [ (q, a, q')
      | ((q, a), q') <- Map.toList (delta dea)
    ]