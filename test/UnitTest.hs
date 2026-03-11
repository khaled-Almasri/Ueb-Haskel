module Main where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import DEA
import DEAProperties
import DEAExamples
import App

main = defaultMain $ testGroup "9. Übungsblatt" [exercise91, exercise92, exercise93, deaPropertyTests]

exercise91 = testGroup "9.1: Ein abstrakter DEA" [
  testCase "initial $ empty 0 == 0" $
    (initial $ empty 0) @?= 0,
  testCase "initial $ setInitial 1 $ empty 0 == 1" $
    (initial $ setInitial 1 $ empty 0) @?= 1,
  testCase "transition (empty 0) 0 'a' == Nothing" $
    (transition (empty 0) 0 'a') @?= Nothing,
  testCase "transition (addTransition 0 'a' (Just 1) $ empty 0) 0 'a' == Just 1" $
    (transition (addTransition 0 'a' (Just 1) $ empty 0) 0 'a') @?= Just 1,
  testCase "transition (addTransition 0 'a' (Nothing) $ addTransition 0 'a' (Just 1) $ empty 0) 0 'a' == Nothing" $
    (transition (addTransition 0 'a' (Nothing) $ addTransition 0 'a' (Just 1) $ empty 0) 0 'a') @?= Nothing,
  testCase "accepting exampleDea 3 == False" $
    (accepting exampleDea 3) @?= False,
  testCase "accepting exampleDeaComplete 3 == True" $
    (accepting exampleDeaComplete 3) @?= True,
  testCase "accepting (makeNotAccepting 3 exampleDeaComplete) 3 == False" $
    (accepting (makeNotAccepting 3 exampleDeaComplete) 3) @?= False,
  testCase "run exampleDeaComplete \"abaab\" == Just 3" $
    (run exampleDeaComplete "abaab") @?= Just 3,
  testCase "run exampleDeaComplete \"ababb\" == Just 2" $
    (run exampleDeaComplete "ababb") @?= Just 2,
  testCase "transitions exampleDeaComplete" $
    (transitions exampleDeaComplete) @?= [(0,'a',1), (0,'b',0), (1,'a',2), (1,'b',1), (2,'a',3), (2,'b',2), (3,'a',3), (3,'b',3)]
  ]

exercise92 = testGroup "9.2: Eine konkrete Konsolenanwendung" [
  testCase "showTransitions exampleDeaComplete" $
    (showTransitions exampleDeaComplete) @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|          *0 |        'a' |         1 |\n|          *0 |        'b' |        *0 |\n|           1 |        'a' |         2 |\n|           1 |        'b' |         1 |\n|           2 |        'a' |        !3 |\n|           2 |        'b' |         2 |\n|          !3 |        'a' |        !3 |\n|          !3 |        'b' |        !3 |\n",
  testCase "showTransitions $ (empty 0 :: DEA Int Char)" $
    (showTransitions $ (empty 0 :: DEA Int Char)) @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' 1\" $ (empty 0 :: DEA Int Char)" $
    (either id showTransitions $ addTransitionByCmd "0 'a' 1" $ (empty 0 :: DEA Int Char)) @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|          *0 |        'a' |         1 |\n",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' X\" $ (empty 0 :: DEA Int Char)" $
    (either id showTransitions $ addTransitionByCmd "0 'a' X" $ (empty 0 :: DEA Int Char)) @?= "Das war nichts. Bitte versuche es noch einmal.",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' 1\" (empty 0 :: DEA Int Char) >>= addTransitionByCmd \"1 'a' 2\" >>= removeTransitionByCmd \"0 'a'\"" $
    (either id showTransitions $ addTransitionByCmd "0 'a' 1" (empty 0 :: DEA Int Char) >>= addTransitionByCmd "1 'a' 2" >>= removeTransitionByCmd "0 'a'") @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|           1 |        'a' |         2 |\n",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' 1\" (empty 0 :: DEA Int Char) >>= toggleAcceptingByCmd \"1\"" $
    (either id showTransitions $ addTransitionByCmd "0 'a' 1" (empty 0 :: DEA Int Char) >>= toggleAcceptingByCmd "1") @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|          *0 |        'a' |        !1 |\n",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' 1\" (empty 0 :: DEA Int Char) >>= toggleAcceptingByCmd \"1\" >>= toggleAcceptingByCmd \"1\"" $
    (either id showTransitions $ addTransitionByCmd "0 'a' 1" (empty 0 :: DEA Int Char) >>= toggleAcceptingByCmd "1" >>= toggleAcceptingByCmd "1") @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|          *0 |        'a' |         1 |\n",
  testCase "either id showTransitions $ addTransitionByCmd \"0 'a' 1\" (empty 0 :: DEA Int Char) >>= setInitialByCmd \"1\"" $
    (either id showTransitions $ addTransitionByCmd "0 'a' 1" (empty 0 :: DEA Int Char) >>= setInitialByCmd "1") @?= "| Zustand (q) | Symbol (a) | Ziel (q') |\n|           0 |        'a' |        *1 |\n",
  testCase "testWord \"\\\"abaab\\\"\" exampleDeaComplete == \"Das Wort \\\"abaab\\\" wird akzeptiert.\"" $
    (testWord "\"abaab\"" exampleDeaComplete) @?= "Das Wort \"abaab\" wird akzeptiert.",
  testCase "testWord \"\\\"ababb\\\"\" exampleDeaComplete == \"Das Wort \\\"ababb\\\" wird nicht akzeptiert.\"" $
    (testWord "\"ababb\"" exampleDeaComplete) @?= "Das Wort \"ababb\" wird nicht akzeptiert."
  ]

exercise93 = testGroup "9.3: Laden und Speichern" [
  testCase "transitionToCmd (0, 'a', 1) == \"+0 'a' 1\"" $
    (transitionToCmd (0, 'a', 1)) @?= "+0 'a' 1",
  testCase "unlines $ deaToCmds exampleDeaComplete" $
    (unlines $ deaToCmds exampleDeaComplete) @?= "*0\n+0 'a' 1\n+0 'b' 0\n+1 'a' 2\n+1 'b' 1\n+2 'a' 3\n+2 'b' 2\n+3 'a' 3\n+3 'b' 3\n!3\n"
  ]

deaPropertyTests = testGroup "DEAProperties (Aufgabe 9.4)" $ deaProperties

