module DEAProperties where

import Test.Tasty
import Test.Tasty.QuickCheck as QC

import DEA

deaProperties = [
  propEmptyHasQAsInitial,
  propSetInitialUpdatesInitial,
  propSetInitialMayBeAppliedMult,
  propEmptyHasNoTransition,
  propTransitionReturnsAddedTransition,
  propTransitionMayBeOverwritten
  ]

type State = Int
type Symbol = Char

-- | Hilfsfunktion zum Erzeugen eines leeren DEA mit gegebenem Anfangszustand.
--   Wird für alle Properties als Ausgangspunkt benutzt.
dea :: State -> DEA State Symbol
dea = empty

-- | Prüft, dass ein leerer DEA genau den Zustand als Anfangszustand besitzt,
--   der beim Erzeugen mit empty übergeben wurde.
--   Sonderfall: Gilt für alle möglichen Zustände.
propEmptyHasQAsInitial = QC.testProperty "empty DEA has q as `initial`" prop
  where
    prop q = (initial $ dea q) === q

-- | Prüft, dass setInitial den Anfangszustand korrekt überschreibt.
--   Sonderfall: Auch wenn der neue Zustand vorher nicht existierte.
propSetInitialUpdatesInitial = QC.testProperty "`setInitial` updates `initial`" prop
  where
     prop q q' = (initial $ setInitial q' (dea q)) === q'

-- | Prüft, dass setInitial mehrfach angewendet werden kann
--   und immer der zuletzt gesetzte Zustand der Anfangszustand ist.
--   Sonderfall: Frühere Anfangszustände werden korrekt überschrieben.
propSetInitialMayBeAppliedMult = QC.testProperty "`setInitial` may be applied multiple times" prop
  where
     prop q q1 q2 = (initial $ setInitial q2 (setInitial q1 (dea q))) === q2

-- | Prüft, dass ein leerer DEA keine Übergänge besitzt.
--   Sonderfall: Für jedes Symbol muss transition Nothing liefern.
propEmptyHasNoTransition = QC.testProperty "empty DEA has no transition" prop
  where
   prop q a = (transition (dea q) q a) === Nothing

-- | Prüft, dass ein mit addTransition hinzugefügter Übergang
--   auch mit transition wieder abgefragt werden kann.
--   Sonderfall: Gilt unabhängig von Zustand und Symbol.
propTransitionReturnsAddedTransition = QC.testProperty "`transition` returns added transition" prop
  where
  prop q a q' = (transition (addTransition q a (Just q') (dea q)) q a) === Just q'

-- | Prüft, dass ein bestehender Übergang überschrieben werden kann.
--   Sonderfall: Der zuletzt hinzugefügte Übergang ist der gültige.
propTransitionMayBeOverwritten = QC.testProperty "transition may be overwritten" prop
  where
   prop q a q1 q2 =
      (transition (addTransition q a (Just q2) (addTransition q a (Just q1) (dea q))) q a) === Just q2
