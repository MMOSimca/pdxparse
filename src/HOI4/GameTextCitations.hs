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
    , Citation 'MsgCountTriggers ["TRIGGER_COUNT_TRIGGERS"]
        (SameWords "At least $AMOUNT|Y$ of the following must be true")
    , Citation 'MsgRandomChance ["RANDOM_EFFECT"]
        (SameWords "§T$CHANCE|%0H$ chance of §!")
      -- The headings of the trigger scopes that go over many things. The game
      -- has keys for the effect scopes' headings too, but no longer uses them.
    , Citation 'MsgAnyCountry ["TRIGGER_ANY_COUNTRY_STARTS"]
        (SameWords "Any country")
    , Citation 'MsgAllCountry ["TRIGGER_ALL_COUNTRY_STARTS"]
        (SameWords "All countries")
    , Citation 'MsgAnyOtherCountry ["TRIGGER_ANY_OTHER_COUNTRY_STARTS"]
        (SameWords "Any other country")
    , Citation 'MsgAllOtherCountry ["TRIGGER_ALL_OTHER_COUNTRY_STARTS"]
        (SameWords "All other countries")
      -- The game spells the two enemy keys it uses in different cases, and has
      -- unused copies spelt the other way.
    , Citation 'MsgAnyEnemyCountry ["TRIGGER_ANY_enemy_COUNTRY_STARTS"]
        (SameWords "Any enemy country")
    , Citation 'MsgAllEnemyCountry ["TRIGGER_ALL_ENEMY_COUNTRY_STARTS"]
        (SameWords "All enemy countries")
    , Citation 'MsgAnyAlliedCountry ["TRIGGER_ANY_ALLIED_COUNTRY_STARTS"]
        (SameWords "Any allied country")
    , Citation 'MsgAllAlliedCountry ["TRIGGER_ALL_ALLIED_COUNTRY_STARTS"]
        (SameWords "All allied countries")
    , Citation 'MsgAnyOccupiedCountry ["TRIGGER_ANY_OCCUPIED_COUNTRY_STARTS"]
        (SameWords "Any occupied country")
    , Citation 'MsgAllOccupiedCountry ["TRIGGER_ALL_OCCUPIED_COUNTRY_STARTS"]
        (SameWords "All occupied countries")
    , Citation 'MsgAnySubjectCountry ["TRIGGER_ANY_SUBJECT_COUNTRY_STARTS"]
        (SameWords "Any Subject Country")
    , Citation 'MsgAllSubjectCountries ["TRIGGER_ALL_SUBJECT_COUNTRIES_STARTS"]
        (SameWords "All Subject Countries")
    , Citation 'MsgAnyGuaranteedCountry ["TRIGGER_ANY_GUARANTEED_COUNTRY"]
        (SameWords "Any guaranteed country")
    , Citation 'MsgAllGuaranteedCountry ["TRIGGER_ALL_GUARANTEED_COUNTRIES"]
        (SameWords "All guaranteed countries")
    , Citation 'MsgAnyState ["TRIGGER_ANY_STATE_STARTS"]
        (SameWords "Any state")
    , Citation 'MsgAllState ["TRIGGER_ALL_STATE_STARTS"]
        (SameWords "All states")
    , Citation 'MsgAnyOwnedState ["TRIGGER_ANY_OWNED_STATE_STARTS"]
        (SameWords "Any owned state")
    , Citation 'MsgAllOwnedState ["TRIGGER_ALL_OWNED_STATE_STARTS"]
        (SameWords "All owned states")
    , Citation 'MsgAnyControlledState ["TRIGGER_ANY_CONTROLLED_STATE_STARTS"]
        (SameWords "Any controlled state")
    , Citation 'MsgAllControlledState ["TRIGGER_ALL_CONTROLLED_STATE_STARTS"]
        (SameWords "All controlled states")
    , Citation 'MsgAnyCoreState ["TRIGGER_ANY_CORE_STATE_STARTS"]
        (SameWords "Any core state")
    , Citation 'MsgAllCoreState ["TRIGGER_ALL_CORE_STATE_STARTS"]
        (SameWords "All core states")
    , Citation 'MsgAnyStateIn ["TRIGGER_ANY_STATE_IN_STARTS"]
        (SameWords "Any state in $NAME|H$")
    , Citation 'MsgAnyStateOf ["TRIGGER_ANY_STATES_OF_STARTS"]
        (SameWords "Any of ($STATES$)")
    , Citation 'MsgAnyCountryOf ["TRIGGER_ANY_COUNTRY_OF_STARTS"]
        (SameWords "Any of ($COUNTRIES$)")
    , Citation 'MsgAllCountryOf ["TRIGGER_ALL_COUNTRY_OF_STARTS"]
        (SameWords "All of ($COUNTRIES$)")
    , Citation 'MsgAnyCountryWithOriginalTag ["TRIGGER_ANY_COUNTRY_WITH_ORIGINAL_TAG"]
        (SameWords "Any country with the same original tag as $COUNTRY|H$")
    , Citation 'MsgAllCountryWithOriginalTag ["TRIGGER_ALL_COUNTRY_WITH_ORIGINAL_TAG"]
        (SameWords "All countries with the same original tag as $COUNTRY|H$")
    , Citation 'MsgAnyMio ["TRIGGER_MIO_ANY_ORGANIZATION_STARTS"]
        (SameWords "Any military industrial organization")
    , Citation 'MsgAllMio ["TRIGGER_MIO_ALL_ORGANIZATION_STARTS"]
        (Reworded "All military industrial organization"
            "The game's is in the singular.")
    , Citation 'MsgAnyNeighborCountry ["TRIGGER_ANY_NEIGHBOR_COUNTRY_STARTS"]
        (Reworded "Any neighbor country"
            "Neighbouring, as the wiki's other headings spell it.")
    , Citation 'MsgAllNeighborCountry ["TRIGGER_ALL_NEIGHBOR_COUNTRY_STARTS"]
        (Reworded "All neighbor countries"
            "Neighbouring, as the wiki's other headings spell it.")
    , Citation 'MsgAnyNeighborState ["TRIGGER_ANY_NEIGHBOR_STATE_STARTS"]
        (Reworded "Any neighbor state"
            "Neighbouring, as the wiki's other headings spell it.")
    , Citation 'MsgAllNeighborState ["TRIGGER_ALL_NEIGHBOR_STATE_STARTS"]
        (Reworded "All neighbor states"
            "Neighbouring, as the wiki's other headings spell it.")
    , Citation 'MsgAnyHomeAreaNeighborCountry ["TRIGGER_ANY_HOME_AREA_NEIGHBOR_COUNTRY_STARTS"]
        (Reworded "Any neighbor country in the home area"
            "Ours says what the home area is: a direct land connection.")
    , Citation 'MsgAnyCountryWithCore ["TRIGGER_ANY_COUNTRY_WITH_CORE_STARTS"]
        (Reworded "Any country with state core"
            "Ours says whose core it is: one on the state in scope.")
    , Citation 'MsgAnyStateDivision ["TRIGGER_ANY_STATE_ARMY_STARTS"]
        (Reworded "Any State Division"
            "Ours says which state the divisions are in.")
    , Citation 'MsgAllClaimant ["TRIGGER_ALL_CLAIMANT_STARTS"]
        (Reworded "All countries with claim on $STATE$"
            "The game names the state, which a wiki page written from script cannot.")
    , Citation 'MsgAnyUnitLeader ["TRIGGER_ANY_UNIT_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAllUnitLeader ["TRIGGER_ALL_UNIT_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAnyArmyLeader ["TRIGGER_ANY_ARMY_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAllArmyLeader ["TRIGGER_ALL_ARMY_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAnyNavyLeader ["TRIGGER_ANY_NAVY_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAllNavyLeader ["TRIGGER_ALL_NAVY_LEADER_STARTS"]
        (SaysMore "that the leaders are employed")
    , Citation 'MsgAnyOperativeLeader ["TRIGGER_ANY_OPERATIVE_LEADER_STARTS"]
        (SaysMore "that the operatives are employed")
    , Citation 'MsgAllOperativeLeader ["TRIGGER_ALL_OPERATIVE_LEADER_STARTS"]
        (SaysMore "that the operatives are employed")
    , Citation 'MsgAnyCharacter ["TRIGGER_ANY_CHARACTER_STARTS"]
        (SaysMore "that the characters are recruited")
    , Citation 'MsgAllCharacter ["TRIGGER_ALL_CHARACTER_STARTS"]
        (SaysMore "that the characters are recruited")
    ]
