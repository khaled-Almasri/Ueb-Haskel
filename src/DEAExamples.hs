module DEAExamples where

import DEA

-- Diese Datei darf nicht geändert werden!

exampleDea =
  addTransition 3 'b' (Just 3) $
  addTransition 3 'a' (Just 3) $
  addTransition 2 'b' (Just 2) $
  addTransition 2 'a' (Just 3) $
  addTransition 1 'b' (Just 1) $
  addTransition 1 'a' (Just 2) $
  addTransition 0 'b' (Just 0) $
  addTransition 0 'a' (Just 1) $
  empty 0

exampleDeaComplete = makeAccepting 3 exampleDea