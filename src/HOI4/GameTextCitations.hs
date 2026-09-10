{-|
Module      : HOI4.GameTextCitations
Description : The game's texts our own messages were worded after

Where a statement keeps a message of our own -- because the game has no sentence
for it, or says less than the wiki wants to -- the game's text it was worded
after is recorded here: which message, which keys, and how our wording stands to
theirs. "HOI4.Settings" checks each record against the localization the game
ships, so that a key that goes away or changes its text is reported and the
message can be looked at again.

A message is named with a Template Haskell quote, so renaming or removing it
breaks the build here rather than leaving a record about nothing.
-}
module HOI4.GameTextCitations (
        Relation (..)
    ,   Citation (..)
    ,   citations
    ) where

import Data.Text (Text)
import Language.Haskell.TH.Syntax (Name)

import HOI4.Messages (ScriptMessage (..))

-- | How a message of ours stands to the game's text it cites.
data Relation
    = SameWords Text
        -- ^ It says what the game says, whose text is this.
    | Reworded Text Text
        -- ^ It says it differently: the game's text, and why ours differs.
    | Fragment
        -- ^ The game has only pieces of a sentence, which ours puts together.
    | SaysMore Text
        -- ^ The game's text leaves out something ours gives: what that is.

-- | One message of ours, and the game's keys it was worded after.
data Citation = Citation
    {   ciMessage :: Name
    ,   ciKeys :: [Text]
    ,   ciRelation :: Relation
    }

-- | Every message of ours worded after a text of the game's.
citations :: [Citation]
citations =
    [ Citation 'MsgAnd ["TRIGGER_AND_STARTS"]
        (SameWords "All of the following must be true")
    , Citation 'MsgOr ["TRIGGER_OR_STARTS"]
        (SameWords "One of the following must be true")
    ]
