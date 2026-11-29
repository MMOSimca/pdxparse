module HOI4.Common (
        ppScript
    ,   ppScriptAt
    ,   ppMany
    ,   ppOne
    ,   negationSupport
    ) where

import Abstract (GenericScript, GenericStatement)
import Doc (Doc)
import HOI4.Messages (Lines, StatementHandler)
import SettingsTypes (PPT)
import HOI4.Types (HOI4Info, NegationSupport)

ppScript :: (HOI4Info g, Monad m) => GenericScript -> PPT g m Doc
ppScriptAt :: (HOI4Info g, Monad m) => Int -> GenericScript -> PPT g m Doc
ppMany :: (HOI4Info g, Monad m) => GenericScript -> PPT g m Lines
ppOne :: (HOI4Info g, Monad m) => StatementHandler g m
negationSupport :: (HOI4Info g, Monad m) => GenericStatement -> PPT g m NegationSupport
