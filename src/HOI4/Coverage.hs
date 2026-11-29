{-|
Module      : HOI4.Coverage
Description : A report of what the game documents and this program does not know

The game's documentation lists every trigger, effect and modifier the engine
reads ("HOI4.Documentation"). Setting that list beside the handler tables and
the modifier table says what a new version of the game has added, and what the
tables still name that the game has dropped, without anyone having to notice a
@\<pre\>@ on a page first.

The report is written to @reports/coverage.txt@ in the output. It is a note for
whoever maintains this program, not something for the wiki. Much of what the
game documents is never used in its own script, so a statement listed here as
having no handler is not a fault until script uses it.
-}
module HOI4.Coverage (
        writeHOI4Coverage
    ) where

import Control.Monad (unless)
import Control.Monad.Trans (MonadIO (..))
import Data.List (sort)
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.Text (Text)
import qualified Data.Text as T

import Text.PrettyPrint.Leijen.Text (Doc)
import qualified Text.PrettyPrint.Leijen.Text as PP

import qualified Doc
import FileIO (Feature (..), writeFeatures)
import SettingsTypes (PPT)
import HOI4.Common (handlerNames)
import HOI4.ModifierTable (modifiersTable)
import HOI4.Types -- everything

-- | Write the coverage report, if the game has documentation to report on.
writeHOI4Coverage :: (HOI4Info g, MonadIO m) => PPT g m ()
writeHOI4Coverage = do
    docs <- getGameDocs
    let documented = not (null (docTriggers docs) && null (docEffects docs)
                            && HM.null (docModifierPlaces docs))
    unless (not documented) $ do
        liftIO $ putStrLn "Writing coverage report."
        handlers <- handlerNames
        writeFeatures "coverage report"
            [Feature { featurePath = Just "reports"
                     , featureId = Just "coverage.txt"
                     , theFeature = Right (coverageReport docs handlers)
                     }]
            return

-- | The report: each list in alphabetical order under a heading that counts
-- it.
coverageReport :: GameDocs -> [Text] -> Doc
coverageReport docs handlers = PP.vsep . concat $
    [ section "Triggers the game documents that have no handler"
        (missing (docTriggers docs) handled)
    , section "Effects the game documents that have no handler"
        (missing (docEffects docs) handled)
    , section "Modifiers the game documents that are not in the modifier table"
        (missing (HM.keys (docModifierPlaces docs)) tabled)
    , section "Modifiers whose decimal places in the table differ from the game's (the game's are used)"
        [ name <> ": table " <> T.pack (show ours) <> ", game " <> T.pack (show theirs)
        | (name, (_, _, Just ours)) <- HM.toList modifiersTable
        , Just theirs <- [HM.lookup name (docModifierPlaces docs)]
        , ours /= theirs ]
    ]
    where
        handled = HS.fromList (map T.toLower handlers)
        tabled = HS.fromList (HM.keys modifiersTable)
        missing names known = [ name | name <- names, not (HS.member (T.toLower name) known) ]
        section title names =
            [ Doc.strictText (title <> " (" <> T.pack (show (length names)) <> ")") ]
            ++ map (Doc.strictText . ("  " <>)) (sort names)
            ++ [ mempty ]
