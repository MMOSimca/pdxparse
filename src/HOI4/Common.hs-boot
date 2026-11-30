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
import HOI4.Types (PPT, NegationSupport)

ppScript :: Monad m => GenericScript -> PPT m Doc
ppScriptAt :: Monad m => Int -> GenericScript -> PPT m Doc
ppMany :: Monad m => GenericScript -> PPT m Lines
ppOne :: Monad m => StatementHandler m
negationSupport :: Monad m => GenericStatement -> PPT m NegationSupport
