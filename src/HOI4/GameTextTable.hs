{-|
Module      : HOI4.GameTextTable
Description : Statements mapped to the game's own wording for them

The game words each trigger and effect in its tooltips through localization
keys named by hand, one engine statement at a time: @has_government@ is written
with @TRIGGER_HAS_IDEOLOGY2@, @owns_state@ with @TRIGGER_OWNS_STATE@, and a good
many keys follow no rule a name could be worked out by. So which key says what
a statement says is kept here, by hand, along with which of the values a handler
works out goes into each of the key's placeholders.

"HOI4.Handlers.GameText" writes a statement from its entry, and "HOI4.Settings"
checks every entry against the localization the game ships, so that a key the
game renames, or whose text loses a placeholder, is reported rather than shown
wrong. A statement with no entry is written by its handler's own message.
-}
module HOI4.GameTextTable (
        Slot (..)
    ,   Sentence (..)
    ,   Override (..)
    ,   Pick (..)
    ,   Wording (..)
    ,   deniable
    ,   Reader (..)
    ,   Field (..)
    ,   FieldKind (..)
    ,   TraitSort (..)
    ,   fieldSlots
    ,   GameTextEntry (..)
    ,   gameTextTable
    ,   ideaSlots
    ,   statIcons
    ,   sentence
    ,   entry
    ,   entryFilling
    ,   readsOwnWay
    ,   readAs
    ,   pickSentences
    ,   wordingSentences
    ,   composedText
    ,   allBinds
    ,   allIcons
    ,   placeholderNames
    ) where

import Control.Monad (foldM)
import Data.List (nub)
import Data.Maybe (catMaybes, isJust)

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Data.Text as T

import MessageTools (ClauseShape (..))
import SettingsTypes (locColourCodes)
import HOI4.Messages (ScriptMessage (..))
import HOI4.Types (HOI4Scope (..))

-- | A value a handler works out for a statement, which goes into one of the
-- placeholders of the game's text for it.
data Slot
    = SlotCountry   -- ^ A country, as its flag.
    | SlotCountryAdjective
        -- ^ A country's adjective, as the game names its people ("German").
        -- No handler works this out yet, so a line that needs it is written
        -- by the handler's own message.
    | SlotState     -- ^ A state, as the wiki's state template.
    | SlotIdea      -- ^ An idea, as its picture, key and name.
    | SlotFocus     -- ^ A national focus, as its icon, id and name.
    | SlotEvent     -- ^ An event, as its title and id.
    | SlotName      -- ^ The localized name of whatever the statement names.
    | SlotNumber    -- ^ The number the statement gives.
    | SlotNumberAs Text
        -- ^ The number the statement gives, written in the format given, as a
        -- placeholder's format would write it: for a line the game puts
        -- together from a number it has written its own way and a text that
        -- only colours it. A stability of 0.5 goes into @$AMOUNT|H$@ as 50%.
    | SlotCharacter -- ^ A character, by name.
    | SlotParty     -- ^ An ideology, as the icon the wiki draws it with.
    | SlotDlc       -- ^ An expansion, as its icon.
    | SlotTrait     -- ^ A trait, by name.
    | SlotOption
        -- ^ What the thing a statement names is set to, where the statement
        -- names both: the option a game rule is set to.
    | SlotField Text
        -- ^ What the field of that name gives, in a statement written as a
        -- block of fields: written the way the field's kind says. See
        -- 'ReadBlock'.
    | SlotScopeCountry
        -- ^ The country the statement stands in, by name. No handler works
        -- this out: it is filled in wherever one country is known to stand
        -- there, and left empty wherever it could be any of several.
    | SlotScopeState
        -- ^ The state the statement stands in, where one state is known to
        -- stand there.
    | SlotScopeProject
        -- ^ The special project the statement stands in, by name.
    | SlotFrom
        -- ^ The place something the statement names runs from, a state or a
        -- province, as the wiki writes it: one end of a railway.
    | SlotTo
        -- ^ The place it runs to: the other end.
    deriving (Eq, Show)

-- | One localization key, and how to fill it in.
data Sentence = Sentence
    {   sKey :: Text
        -- ^ The localization key.
    ,   sBinds :: [(Text, Slot)]
        -- ^ Each placeholder the key's text names, and the value that goes in
        -- it.
    ,   sParts :: [(Text, Sentence)]
        -- ^ Each placeholder the game fills with the text of another key, as
        -- it makes up one line out of several: the "More than" and the
        -- "Stability" of "More than 50% Stability". A part's own placeholders
        -- are filled in along with the rest.
    ,   sIcons :: [(Text, Text)]
        -- ^ Words in the key's text the wiki shows as an icon instead, with
        -- the icon's term: where the game writes "Political Power" the wiki
        -- draws @{{icon|Political Power|1}}@.
    ,   sFix :: Maybe Override
        -- ^ Wording of our own, where the game's will not do.
    } deriving (Show)

-- | Wording of our own in place of the game's for a key. Both texts here are
-- wording, written the way the game writes its own, placeholders and all. Why
-- the game's will not do is said in a comment where the override is made.
data Override
    = Corrected
        {   gameSays :: Text
            -- ^ The game's text as it stood when it was overridden, so that a
            -- game version that changes it -- perhaps to fix it -- is noticed.
        ,   weSay :: Text
            -- ^ What is written instead.
        }
    | Unworded
        {   weSay :: Text
            -- ^ What is written for a key the game uses and ships no text for,
            -- so that in the game the key itself is what shows.
        }
    | Ours
        {   weSay :: Text
            -- ^ What is written for a statement with no key of the game's
            -- behind it at all: the sentence has none, and its words are ours.
        }
    deriving (Show)

-- | Which of several keys a statement is written with, where the game words it
-- differently depending on what it applies to.
data Pick
    = Fixed Sentence
    | ByScope [(HOI4Scope, Sentence)] (Maybe Sentence)
        -- ^ By the scope the statement stands in, e.g. a country's manpower or
        -- a state's population; the last for any other scope.
    | ByIdeaSlot [(Text, Sentence)] Sentence
        -- ^ By the idea's category or advisor slot, as @common/idea_tags@ names
        -- them; the last for any other.
    | ByTarget [(Text, Sentence)] Sentence
        -- ^ By which optional field the statement was written with; the last
        -- where it was written with none of them.
    | ByNumber Slot [(Double, Sentence)] Sentence
        -- ^ By the number the slot holds: one research slot, but any
        -- other number of research slots. The last for any other number.
    | BySign Slot Sentence Sentence
        -- ^ By whether the number in the slot adds or takes away: the first
        -- sentence for a gain and the second for a loss, where the game has a
        -- key for each and writes the number without its sign in both.
    | ByWord Slot [(Text, Pick)] Pick
        -- ^ By the word the slot holds, a yes or a no say; the last for any
        -- other, or for none.
    | ByKnown Slot Pick Pick
        -- ^ By whether there is a value for the slot: the first pick where
        -- there is, and the second, which does without it, where there is not.
    | ByGiven Slot Pick Pick
        -- ^ By whether the slot holds a number given outright: the first pick
        -- where it does, and the second where script gives a variable or a
        -- constant there, whose sign cannot be told.
    deriving (Show)

-- | How the game words a statement.
data Wording
    = Polar { wHolds :: Maybe Pick, wFails :: Maybe Pick }
        -- ^ A condition, said one way when it holds and another when it does
        -- not: "Has national spirit X", "Does not have national spirit X".
    | Compare { wMore :: Pick, wLess :: Pick, wAtLeast :: Maybe Pick, wAtMost :: Maybe Pick }
        -- ^ A number compared, with one key for each way of comparing it.
    | Counted
        {   wCounted :: Slot
        ,   wMoreOf :: Maybe Pick
        ,   wLessOf :: Maybe Pick
        ,   wAtLeastOf :: Maybe Pick
        ,   wAtMostOf :: Maybe Pick
        ,   wExactlyOf :: Maybe Pick
        }
        -- ^ A number compared, the one in the slot, where the game has words
        -- for some ways of comparing it and not for others. A way it has no
        -- words for is said by the one next to it that it has, on the whole
        -- number next along: more than five ships is at least six. So only
        -- something counted in whole numbers is worded this way with a
        -- comparison left out; anything else has all four, the same words
        -- standing for "more than" and "at least" where the game has but one.
        -- A variable can not be moved along, and is written only by the
        -- words for the comparison script makes.
    | Prefix { wHoldsPrefix :: Maybe Pick, wFailsPrefix :: Maybe Pick }
        -- ^ Text the game puts in front of a line the handler's own message
        -- writes, such as the "Not:" in front of a flag.
    | Plain Pick
        -- ^ An effect, which has no polarity.
    | Toggle { wOn :: Pick, wOff :: Pick }
        -- ^ An effect written @= yes@ to turn something on and @= no@ to turn
        -- it off again, with a key for each.
    | Header Pick
        -- ^ The heading over a block, e.g. "Any owned state".
    | Listed Pick [(Slot, Pick)]
        -- ^ An effect with more to say than one line holds: what it does, and
        -- under that a line for each of the slots that has a value, in the
        -- order they are given here.
    deriving (Show)

-- | How a statement's script is read to find the values its wording is filled
-- in with. This is what makes an entry here the whole of what there is to say
-- about a statement: "HOI4.Common" builds the statement's handler from it, so
-- the statement is named nowhere else.
data Reader
    = ReadYesNo
        -- ^ Written @= yes@ or @= no@.
    | ReadAlways
        -- ^ Written @= yes@ and no other way: an effect that takes nothing
        -- to say what it does.
    | ReadCountry
        -- ^ Names a country, by tag or by what a scope stands for.
    | ReadState
        -- ^ Names a state.
    | ReadName
        -- ^ Names something by a key with a localized name.
    | ReadScriptName
        -- ^ Names something by what script calls it, which has no localized
        -- name and is written out as it stands, in typewriter face.
    | ReadNumber
        -- ^ Gives a number.
    | ReadNumberOrVar (Text -> ScriptMessage)
        -- ^ Gives a number, or a variable holding one, which the game has no
        -- words for and the message says.
    | ReadComparison Text Text (Text -> Text -> ScriptMessage)
        -- ^ Compares a number: our words for @>@ and @<@ and the message that
        -- takes them, for the comparison with a variable the game has no
        -- words for.
    | ReadCompared
        -- ^ Compares a number, or a variable holding one, with words of the
        -- game's for every way it is compared.
    | ReadStat Text Text (Text -> Text -> Text -> ScriptMessage)
        -- ^ Adds to one of a country's stats: its icon, its localization key
        -- and the message for the amount given as a variable.
    | ReadFocus
        -- ^ Names a national focus.
    | ReadIdea
        -- ^ Names an idea, or several.
    | ReadBlock (Maybe Text) [Field]
        -- ^ Written as a block of fields, each a value of its own: the fields
        -- it may have, and the one a value written bare, with no block round
        -- it, stands for. Each field's value fills the 'SlotField' of its
        -- name. None has to be there: a sentence that names one the script
        -- left out is not written, and a pick may choose between sentences by
        -- which are there ('ByKnown'). A value written bare says nothing of
        -- the other fields, and fills none of them.
    | ReadHandler
        -- ^ Read by a handler of its own, named for the statement in the
        -- handler table in "HOI4.Common", because reading it takes something
        -- only code can say.
    | ReadHandlerFilling [Text]
        -- ^ As 'ReadHandler', for a handler that works out values no slot of
        -- its own stands for -- a province list, an opinion modifier's value,
        -- the time an idea lasts -- and hands each over as the 'SlotField' of
        -- the name given here, which its wording fills in. The startup check
        -- holds the wording to these names as it holds a block's to its fields.

-- | One field of a statement written as a block.
data Field = Field
    {   fName :: Text
        -- ^ What script calls it. A field called @*@ stands for every field
        -- the entry does not name, for a block most of which the line has no
        -- need to say.
    ,   fKind :: FieldKind
    }

-- | What a field holds, and so how its value is written.
data FieldKind
    = FieldCountry
        -- ^ A country, written as its flag.
    | FieldState
        -- ^ A state, written as the wiki's state template.
    | FieldName
        -- ^ A key with a localized name, written as that name.
    | FieldScriptName
        -- ^ A name of script's own, written as it stands in typewriter face.
    | FieldNumber
        -- ^ A number, the name of a script constant that stands for one, or a
        -- variable holding one, which is written by name in typewriter face.
    | FieldNameOrAll
        -- ^ As 'FieldName', where script may write @all@ for every such thing
        -- there is: that fills no slot, and the sentence that does without
        -- the name says so.
    | FieldNumberOrAll
        -- ^ As 'FieldNumber', where script may write @all@ for however many
        -- there are, which fills no slot.
    | FieldNames
        -- ^ A list of keys with localized names, written as those names with
        -- commas between them.
    | FieldBuilding
        -- ^ A building, as the icon the wiki draws it with.
    | FieldResource
        -- ^ A resource, as the icon the wiki draws it with.
    | FieldProvince
        -- ^ A province, by name where it has one and by number where not.
    | FieldCharacter
        -- ^ A character, by name.
    | FieldParty
        -- ^ An ideology, as the icon the wiki draws its party with.
    | FieldTrait TraitSort
        -- ^ A trait, by name. What the trait grants is written under the
        -- statement's line.
    | FieldText
        -- ^ A text of script's own, written as it stands.
    | FieldRegion
        -- ^ A strategic region, by name.
    | FieldDays
        -- ^ A number of days, written as the time it comes to. No days at
        -- all is left as the number 0, for a pick to tell by ('ByNumber').
    | FieldCompared
        -- ^ A number the block compares something with, or a variable holding
        -- one: written @>@, @<@ or @=@, which is what the statement's
        -- comparison is.
    | FieldAs Text FieldKind
        -- ^ Another way script has of writing the field named, whose slot it
        -- fills.
    | FieldEvent
        -- ^ An event, written as its title with its id behind it.
    | FieldYesNo
        -- ^ A yes or no the line says either way, written as that word.
    | FieldBlock [Field]
        -- ^ A block of fields of its own. Each fills the slot of its name
        -- with this field's name and a dot before it: the @state@ of an
        -- @attacker@ fills @attacker.state@.
    | FieldFlag
        -- ^ A yes or no. Its slot is filled, with nothing, where it is yes,
        -- for a pick to tell by.
    | FieldFlagOn
        -- ^ A yes or no that is yes where the block leaves it out. Its slot
        -- is filled as a 'FieldFlag''s is.
    | FieldUnsaid
        -- ^ Something the line has no need to say.
    | FieldFocus
        -- ^ A national focus, as the wiki names one in a line. A focus nothing
        -- is known of leaves the statement written as script.
    | FieldDecision
        -- ^ A decision or mission, as a link to it under its name.
    | FieldShowsModifiers
        -- ^ Whether the game draws what the decision the block names grants
        -- while it runs. Set to @yes@, the decision's modifiers are written
        -- under the line; the line itself says nothing of it.
    | FieldIdeology
        -- ^ An ideology, as the icon the wiki draws the belief with. A pronoun,
        -- which stands for whichever party rules, fills no slot.
    | FieldIcon
        -- ^ A name of script's own the wiki draws as the icon of that name: a
        -- resource.
    | FieldNameIcon
        -- ^ A key with a localized name, written as the icon the wiki draws
        -- by that name: a level of autonomy.

-- | Whose trait a trait is, which is where what it grants is looked up.
data TraitSort
    = LeaderTrait   -- ^ A country leader's or an advisor's.
    | UnitTrait     -- ^ A unit leader's.

-- | The name of every slot a block's fields fill.
fieldSlots :: [Field] -> [Text]
fieldSlots = concatMap slots
    where
        slots (Field name (FieldBlock within)) = map ((name <> ".") <>) (fieldSlots within)
        slots (Field _ (FieldAs name _)) = [name]
        slots (Field name _) = [name]

-- | A statement's entry: how its script is read, how the game words it, and
-- how the line reads where that cannot be told from its words.
data GameTextEntry = GameTextEntry
    {   gtReader :: Reader
    ,   gtWording :: Wording
    ,   gtShape :: Maybe ClauseShape
    }

-- | Every statement written in the game's words, keyed on its name in lower
-- case.
gameTextTable :: HashMap Text GameTextEntry
gameTextTable = HM.fromList
    [ -- Countries
      ("country_exists", readAs ReadCountry $ polar
            (sentence "TRIGGER_COUNTRY_EXISTS" country)
            (sentence "TRIGGER_COUNTRY_DOES_NOT_EXIST" country))
    , ("original_tag", readAs ReadCountry $ polar
            (sentence "ORIGINAL_TAG_IS" country)
            (sentence "ORIGINAL_TAG_IS_NOT" country))
    , ("tag", entry $ Polar
            (Just (countryOrPerson "TRIGGER_COUNTRY_IS" "TRIGGER_TAG_UNITLEADER"))
            (Just (countryOrPerson "TRIGGER_COUNTRY_IS_NOT" "TRIGGER_TAG_NOT_UNITLEADER")))
    , ("has_government", entry $ polar
            (sentence "TRIGGER_HAS_IDEOLOGY2" [("IDEOLOGY", SlotParty)])
            (sentence "TRIGGER_HAS_NOT_IDEOLOGY2" [("IDEOLOGY", SlotParty)]))
    , ("has_dlc", entry $ polar
            (sentence "DLC_IS_ENABLED" [("DLC", SlotDlc)])
            (sentence "DLC_IS_NOT_ENABLED" [("DLC", SlotDlc)]))
      -- Relations
    , ("has_war_with", readAs ReadCountry $ polar
            (sentence "TRIGGER_HAS_WAR_WITH" country)
            (sentence "TRIGGER_HAS_NOT_WAR_WITH" country))
    , ("is_ally_with", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_FRIEND" [("OTHER", SlotCountry)])
            (sentence "TRIGGER_IS_NOT_FRIEND" [("OTHER", SlotCountry)]))
    , ("is_in_faction_with", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_IN_FACTION_WITH" country)
            (sentence "TRIGGER_IS_NOT_IN_FACTION_WITH" country))
    , ("is_subject_of", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_SUBJECT_OF" [("MASTER", SlotCountry)])
            (sentence "TRIGGER_IS_NOT_SUBJECT_OF" [("MASTER", SlotCountry)]))
      -- Ideas, focuses, research and modifiers
    , ("has_idea", readAs ReadIdea $ Polar
            (Just (byIdeaSlot "TRIGGER_HAS_IDEA_"))
            (Just (byIdeaSlot "TRIGGER_HAS_NOT_IDEA_")))
    , ("has_completed_focus", readAs ReadFocus $ polar
            (sentence "TRIGGER_HAS_COMPLETED_FOCUS" [("FOCUS", SlotFocus)])
            (sentence "TRIGGER_HAS_NOT_COMPLETED_FOCUS" [("FOCUS", SlotFocus)]))
    , ("has_tech", readAs ReadName $ polar
            (sentence "TRIGGER_HAS_TECH" [("TECH", SlotName)])
            (sentence "TRIGGER_HAS_NOT_TECH" [("TECH", SlotName)]))
    , ("has_dynamic_modifier", entry $ polar
            (sentence "TRIGGER_HAS_DYMAMIC_MODIFIER" named)
            (sentence "TRIGGER_HAS_NOT_DYMAMIC_MODIFIER" named))
      -- Characters
    , ("has_trait", readAs ReadName $ polar
            (sentence "TRIGGER_HAS_TRAIT" named)
            (sentence "TRIGGER_HAS_NOT_TRAIT" named))
      -- States
    , ("state", readAs ReadState $ polar
            (sentence "TRIGGER_STATE_ID" [("NAME", SlotState)])
            (sentence "TRIGGER_STATE_ID_NOT" [("NAME", SlotState)]))
    , ("owns_state", readAs ReadState $ polar
            (sentence "TRIGGER_OWNS_STATE" state)
            (sentence "TRIGGER_NOT_OWNS_STATE" state))
    , ("controls_state", readAs ReadState $ polar
            (sentence "TRIGGER_CONTROLS_STATE" state)
            (sentence "TRIGGER_NOT_CONTROLS_STATE" state))
    , ("is_owned_by", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_OWNED_BY" country)
            (sentence "TRIGGER_IS_NOT_OWNED_BY" country))
    , ("is_controlled_by", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_CONTROLLED_BY" country)
            (sentence "TRIGGER_IS_NOT_CONTROLLED_BY" country))
    , ("is_core_of", readAs ReadCountry $ polar
            (sentence "TRIGGER_STATE_CORE_OF_COUNTRY" country)
            (sentence "TRIGGER_STATE_NOT_CORE_OF_COUNTRY" country))
      -- Flags. The game writes nothing in front of a flag that is set and
      -- "Not:" in front of one that is not, and the flag's own line follows.
    , ("has_country_flag", entry $ flag "TRIGGER_COUNTRY_FLAG_SET" "TRIGGER_COUNTRY_FLAG_NOT_SET")
    , ("has_global_flag", entry $ flag "TRIGGER_GLOBAL_FLAG_SET" "TRIGGER_GLOBAL_FLAG_NOT_SET")
    , ("has_state_flag", entry $ flag "TRIGGER_STATE_FLAG_SET" "TRIGGER_STATE_FLAG_NOT_SET")
      -- The game names the character whose flag it is, who is whoever the
      -- statement stands in and is named by the line above it.
    , ("has_character_flag", entry $ Prefix
            (Just (Fixed (override "TRIGGER_CHARACTER_FLAG_SET" [] Corrected { gameSays = "$CHARACTER|H$:", weSay = "" })))
            (Just (Fixed (override "TRIGGER_CHARACTER_FLAG_NOT_SET" [] Corrected { gameSays = "$CHARACTER|H$: Not:", weSay = "Not:" }))))
      -- Conditions written yes or no. Worded by us alone, further down: is_ai,
      -- is_country_leader, is_border_conflict, is_demilitarized_zone,
      -- and has_border_war, whose game text names the scope, which a
      -- yes or no cannot fill; advisor_can_be_fired, whose text starts with the
      -- advisor slot; is_political_advisor, is_army_chief and is_air_chief, whose
      -- game text leaves out that they must be hired, and is_leading_army, which
      -- leaves out that the army is a single one; is_in_home_area, which has no
      -- words for not holding; and is_island_state, which the game writes as
      -- "Always true".
    , ("always", (readAs ReadYesNo $ yesNo "TRIGGER_ALWAYS_TRUE" "TRIGGER_ALWAYS_FALSE") { gtShape = Just Standalone })
    , ("exists", readAs ReadYesNo $ yesNo "TRIGGER_EXISTS" "TRIGGER_DOES_NOT_EXIST")
    , ("is_subject", readAs ReadYesNo $ yesNo "TRIGGER_IS_SUBJECT" "TRIGGER_IS_NOT_SUBJECT")
    , ("is_puppet", readAs ReadYesNo $ yesNo "TRIGGER_IS_PUPPET" "TRIGGER_IS_NOT_PUPPET")
    , ("is_major", readAs ReadYesNo $ yesNo "TRIGGER_IS_MAJOR" "TRIGGER_IS_NOT_MAJOR")
    , ("is_faction_leader", readAs ReadYesNo $ yesNo "TRIGGER_IS_FACTION_LEADER" "TRIGGER_IS_NOT_FACTION_LEADER")
    , ("is_in_faction", readAs ReadYesNo $ yesNo "TRIGGER_IS_IN_FACTION" "TRIGGER_IS_NOT_IN_FACTION")
    , ("is_government_in_exile", readAs ReadYesNo $ yesNo "TRIGGER_IS_GOVERNMENT_IN_EXILE" "TRIGGER_NOT_IS_GOVERNMENT_IN_EXILE")
    , ("has_elections", readAs ReadYesNo $ yesNo "TRIGGER_HAS_ELECTIONS" "TRIGGER_HAS_NOT_ELECTIONS")
    , ("has_any_power_balance", readAs ReadYesNo $ yesNo "TRIGGER_HAS_ANY_POWER_BALANCE" "TRIGGER_HAS_NOT_ANY_POWER_BALANCE")
    , ("has_intelligence_agency", readAs ReadYesNo $ yesNo "TRIGGER_HAS_CREATED_AGENCY" "TRIGGER_HAS_NOT_CREATED_AGENCY")
    , ("has_attache", readAs ReadYesNo $ yesNo "TRIGGER_HAS_ATTACHE" "TRIGGER_HAS_NOT_ATTACHE")
    , ("has_army_ledger", readAs ReadYesNo $ yesNo "TRIGGER_HAS_ARMY_LEDGER" "TRIGGER_HAS_NOT_ARMY_LEDGER")
    , ("has_navy_ledger", readAs ReadYesNo $ yesNo "TRIGGER_HAS_NAVY_LEDGER" "TRIGGER_HAS_NOT_NAVY_LEDGER")
    , ("has_air_ledger", readAs ReadYesNo $ yesNo "TRIGGER_HAS_AIR_LEDGER" "TRIGGER_HAS_NOT_AIR_LEDGER")
    , ("is_ironman", readAs ReadYesNo $ yesNo "TRIGGER_IS_IRONMAN" "TRIGGER_IS_NOT_IRONMAN")
    , ("has_war", readAs ReadYesNo $ yesNo "TRIGGER_HAS_WAR" "TRIGGER_HAS_NOT_WAR")
    , ("has_war_with_major", readAs ReadYesNo $ yesNo "TRIGGER_HAS_WAR_WITH_MAJOR" "TRIGGER_HAS_NOT_WAR_WITH_MAJOR")
    , ("has_defensive_war", readAs ReadYesNo $ yesNo "TRIGGER_HAS_DEFENSIVE_WAR" "TRIGGER_HAS_NOT_DEFENSIVE_WAR")
    , ("has_offensive_war", readAs ReadYesNo $ yesNo "TRIGGER_HAS_OFFENSIVE_WAR" "TRIGGER_HAS_NOT_OFFENSIVE_WAR")
    , ("has_capitulated", readAs ReadYesNo $ yesNo "TRIGGER_HAS_CAPITULATED" "TRIGGER_HAS_NOT_CAPITULATED")
    , ("has_civil_war", readAs ReadYesNo $ yesNo "TRIGGER_IS_IN_CIVIL_WAR" "TRIGGER_IS_NOT_IN_CIVIL_WAR")
    , ("is_capital", readAs ReadYesNo $ yesNo "TRIGGER_IS_CAPITAL" "TRIGGER_IS_NOT_CAPITAL")
    , ("is_coastal", readAs ReadYesNo $ yesNo "TRIGGER_IS_COASTAL" "TRIGGER_IS_NOT_COASTAL")
    , ("impassable", readAs ReadYesNo $ yesNo "TRIGGER_IS_IMPASSABLE" "TRIGGER_IS_NOT_IMPASSABLE")
    , ("has_resistance", readAs ReadYesNo $ yesNo "TRIGGER_HAS_RESISTANCE" "TRIGGER_HAS_NOT_RESISTANCE")
    , ("has_active_resistance", readAs ReadYesNo $ yesNo "TRIGGER_HAS_ACTIVE_RESISTANCE" "TRIGGER_HAS_NOT_ACTIVE_RESISTANCE")
    , ("is_mio_available", readAs ReadYesNo $ yesNo "TRIGGER_MIO_IS_AVAILABLE" "TRIGGER_MIO_IS_NOT_AVAILABLE")
    , ("is_advisor", readAs ReadYesNo $ yesNo "TRIGGER_IS_ADVISOR" "TRIGGER_IS_NOT_ADVISOR")
    , ("is_hired_as_advisor", readAs ReadYesNo $ yesNo "TRIGGER_IS_HIRED_AS_ADVISOR" "TRIGGER_IS_NOT_HIRED_AS_ADVISOR")
    , ("is_unit_leader", readAs ReadYesNo $ yesNo "TRIGGER_IS_UNIT_LEADER" "TRIGGER_IS_NOT_UNIT_LEADER")
    , ("is_army_leader", readAs ReadYesNo $ yesNo "TRIGGER_IS_ARMY_LEADER" "TRIGGER_IS_NOT_ARMY_LEADER")
    , ("is_navy_leader", readAs ReadYesNo $ yesNo "TRIGGER_IS_NAVY_LEADER" "TRIGGER_IS_NOT_NAVY_LEADER")
    , ("is_corps_commander", readAs ReadYesNo $ yesNo "TRIGGER_IS_CORPS_COMMANDER" "TRIGGER_IS_NOT_CORPS_COMMANDER")
    , ("is_field_marshal", readAs ReadYesNo $ polar
            (misspelt "TRIGGER_IS_FIELD_MARSHALL" "Is a §HField Marshall§!" "Is a §HField Marshal§!")
            (misspelt "TRIGGER_IS_NOT_FIELD_MARSHALL" "Is not a §HField Marshall§!" "Is not a §HField Marshal§!"))
    , ("is_operative", readAs ReadYesNo $ yesNo "TRIGGER_IS_OPERATIVE" "TRIGGER_IS_NOT_OPERATIVE")
    , ("is_general_captured", readAs ReadYesNo $ yesNo "TRIGGER_GENERAL_CAPTURED" "TRIGGER_GENERAL_NOT_CAPTURED")
    , ("is_operative_captured", readAs ReadYesNo $ yesNo "TRIGGER_IS_OPERATIVE_CAPTURED" "TRIGGER_IS_OPERATIVE_NOT_CAPTURED")
      -- The game words these by what the scope is. Where no one leader stands
      -- behind the scope, as on the wiki, the game names no kind of command.
    , ("is_assigned", readAs ReadYesNo $ Polar
            (Just (ByScope [(HOI4Operative, sentence "TRIGGER_IS_ASSIGNED_OPERATIVE" [])]
                           (Just (sentence "TRIGGER_IS_ASSIGNED_ARMY_OR_NAVY" []))))
            (Just (ByScope [(HOI4Operative, sentence "TRIGGER_NOT_IS_ASSIGNED_OPERATIVE" [])]
                           (Just (sentence "TRIGGER_NOT_IS_ASSIGNED_ARMY_OR_NAVY" [])))))
    , ("is_female", readAs ReadYesNo $ Polar
            (Just (ByScope [(HOI4Country, sentence "TRIGGER_IS_FEMALE_LEADER_COUNTRY" [])]
                           (Just (sentence "TRIGGER_IS_FEMALE_LEADER_ARMY" []))))
            (Just (ByScope [(HOI4Country, sentence "TRIGGER_IS_NOT_FEMALE_LEADER_COUNTRY" [])]
                           (Just (sentence "TRIGGER_IS_NOT_FEMALE_LEADER_ARMY" [])))))
      -- Things a statement names by their localised name. Left to our own
      -- messages: has_country_leader_with_trait, has_country_leader_ideology,
      -- has_ideology, has_ideology_group, is_character_slot, has_advisor_role and
      -- has_completed_faction_goal, whose game text names the scope;
      -- occupation_law, whose game text asks for a placeholder the game never
      -- fills; has_template_majority_unit, which the game says "containing" of;
      -- is_character, whose text opens in lower case; is_in_tech_sharing_group
      -- and has_design_based_on, whose game text says less than ours; and the
      -- doctrine and faction goal statements, whose names come from their
      -- definitions rather than their own keys.
    , ("has_template", readAs ReadName $ namedBy "TEMPLATE" "TRIGGER_HAS_TEMPLATE" "TRIGGER_HAS_NOT_TEMPLATE")
    , ("has_template_containing_unit", readAs ReadName $ namedBy "UNIT" "TRIGGER_HAS_TEMPLATE_CONTAINING_UNIT" "TRIGGER_HAS_NOT_TEMPLATE_CONTAINING_UNIT")
    , ("division_has_battalion_in_template", readAs ReadName $ namedBy "TYPE" "TRIGGER_UNIT_HAS_BATTALION_TEMPLATE" "TRIGGER_UNIT_HAS_NOT_BATTALION_TEMPLATE")
    , ("is_on_continent", readAs ReadName $ namedBy "CONTINENT" "TRIGGER_IS_ON_CONTINENT" "TRIGGER_IS_NOT_ON_CONTINENT")
    , ("has_idea_with_trait", readAs ReadName $ namedBy "TRAIT" "TRIGGER_HAS_IDEA_WITH_TRAIT" "TRIGGER_HAS_NOT_IDEA_WITH_TRAIT")
    , ("has_state_category", readAs ReadName $ namedBy "CATEGORY" "TRIGGER_HAS_STATE_CATEGORY" "TRIGGER_HAS_NOT_STATE_CATEGORY")
    , ("is_researching_technology", readAs ReadName $ namedBy "TECHNOLOGY" "TRIGGER_IS_RESEARCHING_TECHNOLOGY" "TRIGGER_IS_NOT_RESEARCHING_TECHNOLOGY")
    , ("is_special_project_completed", entry $ namedBy "PROJECT" "TRIGGER_IS_SPECIAL_PROJECT_COMPLETED" "TRIGGER_IS_NOT_SPECIAL_PROJECT_COMPLETED")
    , ("is_special_project_being_researched", entry $ namedBy "PROJECT" "TRIGGER_IS_SPECIAL_PROJECT_BEING_RESEARCHED" "TRIGGER_IS_NOT_SPECIAL_PROJECT_BEING_RESEARCHED")
    , ("has_rule", entry $ namedBy "RULE" "TRIGGER_HAS_RULE" "TRIGGER_HAS_NOT_RULE")
    , ("has_facility_specialization", readAs ReadName $ namedBy "SPECIALIZATION" "HAS_FACILITY_WITH_SPECIALIZATION" "NOT_HAS_FACILITY_WITH_SPECIALIZATION")
    , ("has_mio_trait", readAs ReadName $ namedBy "TRAIT" "TRIGGER_MIO_HAS_TRAIT" "TRIGGER_MIO_NOT_HAS_TRAIT")
      -- Amounts of a stat added. The game names the stat in words where the
      -- wiki draws its icon.
    , ("add_political_power", readAs (ReadStat "Political Power" "POLITICAL_POWER" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "POLITICS_ADD_POLITICAL_POWER" "Political Power" "Political Power")))
    , ("add_command_power", readAs (ReadStat "Command Power" "COMMAND_POWER" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_COMMAND_POWER" "Command Power" "Command Power")))
    , ("add_stability", readAs (ReadStat "Stability" "STABILITY" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_STABILITY" "Stability" "Stability")))
    , ("add_war_support", readAs (ReadStat "War Support" "WAR_SUPPORT" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_WAR_SUPPORT" "War Support" "War Support")))
    , ("air_experience", readAs (ReadStat "Air Exp" "AIR_EXPERIENCE" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_AIR_EXPERIENCE" "Air Experience" "Air Exp")))
    , ("army_experience", readAs (ReadStat "Army Exp" "ARMY_EXPERIENCE" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_ARMY_EXPERIENCE" "Army Experience" "Army Exp")))
    , ("navy_experience", readAs (ReadStat "Navy Exp" "NAVY_EXPERIENCE" MsgGainLoseLocIconVar) $ Plain (Fixed (statAmount "EFFECT_ADD_NAVY_EXPERIENCE" "Navy Experience" "Navy Exp")))
      -- A state's manpower is its population, which the wiki has no icon for.
    , ("add_manpower", readAs (ReadStat "Manpower" "MANPOWER" MsgGainLoseLocIconVar) $ Plain (ByScope
            [(HOI4ScopeState, sentence "EFFECT_MANPOWER_ADD_STATE" amount)]
            (Just (statAmount "EFFECT_MANPOWER_ADD_COUNTRY" "Manpower" "Manpower"))))
      -- Conditions on a country or state named in them. Left to our own
      -- messages: has_border_war_with and has_annex_war_goal, whose game text
      -- names the scope; is_on_same_continent_as, whose game text never says
      -- what the scope is on the same continent as; and is_lend_leasing, whose
      -- keys have no text.
    , ("has_full_control_of_state", readAs ReadState $ polar
            (sentence "TRIGGER_FULL_CONTROLS_STATE" state)
            (sentence "TRIGGER_NOT_FULL_CONTROLS_STATE" state))
    , ("is_fully_controlled_by", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_FULLY_CONTROLLED_BY" "TRIGGER_NOT_FULLY_CONTROLLED_BY")
      -- The game's words for a state not both owned and controlled read as
      -- neither, though being only one of the two fails the condition too.
    , ("is_owned_and_controlled_by", readAs ReadCountry $ polar
            (sentence "TRIGGER_IS_OWNED_AND_CONTROLLED_BY" country)
            (override "TRIGGER_IS_NOT_OWNED_AND_CONTROLLED_BY" country Corrected
                { gameSays = "Not owned and controlled by $COUNTRY|H$"
                , weSay = "Not both owned and controlled by $COUNTRY|H$" }))
    , ("is_claimed_by", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_STATE_CLAIMED_BY_COUNTRY" "TRIGGER_STATE_NOT_CLAIMED_BY_COUNTRY")
    , ("occupied_country_tag", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_WAR_OCCUPIED_TAG_IS" "TRIGGER_HAS_NOT_OCCUPIED_TAG_IS_NOT")
      -- The game calls not being in a defensive war with a country being at
      -- peace with it, but an offensive war with it fails the condition too.
      -- For not being in an offensive war with it the game looks a key up
      -- that has no text in any language, so the key itself is what it shows;
      -- ours is its words for the defensive war with the one word changed.
    , ("has_defensive_war_with", readAs ReadCountry $ polar
            (sentence "TRIGGER_HAS_DEFENSIVE_WAR_WITH" country)
            (override "TRIGGER_HAS_NOT_DEFENSIVE_WAR_WITH" country Corrected
                { gameSays = "At peace with @$TAG$§Y$COUNTRY$§!"
                , weSay = "Is not at defensive war with @$TAG$§Y$COUNTRY$§!" }))
    , ("has_offensive_war_with", readAs ReadCountry $ polar
            (sentence "TRIGGER_HAS_OFFENSIVE_WAR_WITH" country)
            (override "TRIGGER_HAS_NOT_OFFENSIVE_WAR_WITH" country Unworded
                { weSay = "Is not at offensive war with @$TAG$§Y$COUNTRY$§!" }))
    , ("has_war_together_with", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_WAR_TOGETHER_WITH" "TRIGGER_HAS_NOT_WAR_TOGETHER_WITH")
    , ("has_truce_with", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_TRUCE_WITH" "TRIGGER_HAS_NOT_TRUCE_WITH")
    , ("can_declare_war_on", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_CAN_DECLARE_WAR_ON" "TRIGGER_NOT_CAN_DECLARE_WAR_ON")
    , ("is_justifying_wargoal_against", readAs ReadCountry $ polar
            ((sentence "TRIGGER_IS_JUSTIFYING_WARGOAL_AGAINST" country) { sIcons = [("war goal", "war goal")] })
            ((sentence "TRIGGER_IS_NOT_JUSTIFYING_WARGOAL_AGAINST" country) { sIcons = [("war goal", "war goal")] }))
    , ("civilwar_target", readAs ReadCountry $ countryBy "COUNTRY" "CIVILWAR_TARGET_IS" "CIVILWAR_TARGET_IS_NOT")
    , ("has_guaranteed", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_GUARANTEED" "TRIGGER_HAS_NOT_GUARANTEED")
    , ("is_guaranteed_by", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_IS_GUARANTEED_BY" "TRIGGER_IS_NOT_GUARANTEED_BY")
      -- "Has not military access to" is not English.
    , ("has_military_access_to", readAs ReadCountry $ polar
            (sentence "TRIGGER_HAS_MILITARY_ACCESS_TO" country)
            (override "TRIGGER_HAS_NOT_MILITARY_ACCESS_TO" country Corrected
                { gameSays = "Has not military access to $COUNTRY|H$"
                , weSay = "Does not have military access to $COUNTRY|H$" }))
    , ("gives_military_access_to", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_GIVES_MILITARY_ACCESS_TO" "TRIGGER_GIVES_NOT_MILITARY_ACCESS_TO")
    , ("has_non_aggression_pact_with", readAs ReadCountry $ polar
            ((sentence "TRIGGER_HAS_NAP_WITH" country) { sIcons = [("non-aggression pact", "nap")] })
            ((sentence "TRIGGER_HAS_NOT_NAP_WITH" country) { sIcons = [("non-aggression pact", "nap")] }))
    , ("has_subject", readAs ReadCountry $ countryBy "SUBJECT" "TRIGGER_HAS_SUBJECT" "TRIGGER_HAS_NOT_SUBJECT")
    , ("is_puppet_of", readAs ReadCountry $ countryBy "MASTER" "TRIGGER_IS_PUPPET_OF" "TRIGGER_IS_NOT_PUPPET_OF")
    , ("is_neighbor_of", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_IS_NEIGHBOR_OF" "TRIGGER_IS_NOT_NEIGHBOR_OF")
    , ("is_exiled_in", readAs ReadCountry $ countryBy "HOST" "TRIGGER_IS_EXILED_IN" "TRIGGER_IS_NOT_EXILED_IN")
    , ("is_hosting_exile", readAs ReadCountry $ countryBy "EXILE" "TRIGGER_IS_HOSTING_EXILE" "TRIGGER_NOT_IS_HOSTING_EXILE")
    , ("has_attache_from", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_ATTACHE_FROM" "TRIGGER_HAS_NOT_ATTACHE_FROM")
    , ("is_embargoed_by", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_IS_EMBARGOED_BY" "TRIGGER_IS_NOT_EMBARGOED_BY")
    , ("is_embargoing", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_IS_EMBARGOING" "TRIGGER_IS_NOT_EMBARGOING")
    , ("has_market_access_with", readAs ReadCountry $ countryBy "COUNTRY" "TRIGGER_HAS_MARKET_ACCESS_WITH" "TRIGGER_HAS_NOT_MARKET_ACCESS_WITH")
      -- Effects on a state, a country or a thing named in them.
    , ("add_state_claim", readAs ReadState $ effect "EFFECT_ADD_STATE_CLAIM" state)
    , ("remove_state_claim", readAs ReadState $ effect "EFFECT_REMOVE_STATE_CLAIM" state)
    , ("add_state_core", readAs ReadState $ effect "EFFECT_ADD_STATE_CORE" state)
    , ("remove_state_core", readAs ReadState $ effect "EFFECT_REMOVE_STATE_CORE" state)
    , ("set_state_controller", readAs ReadState $ effect "EFFECT_SET_STATE_CONTROLLER" state)
    , ("set_state_owner", readAs ReadState $ effect "EFFECT_SET_STATE_OWNER" state)
    , ("transfer_state", readAs ReadState $ effect "EFFECT_TRANSFER_STATE" state)
    , ("remove_resource_rights", readAs ReadState $ effect "EFFECT_REMOVE_RESOURCE_RIGHTS" state)
    , ("add_claim_by", readAs ReadCountry $ effect "EFFECT_ADD_CLAIM_BY" country)
    , ("remove_claim_by", readAs ReadCountry $ effect "EFFECT_REMOVE_CLAIM_BY" country)
    , ("add_core_of", readAs ReadCountry $ effect "EFFECT_ADD_CORE_OF" country)
    , ("remove_core_of", readAs ReadCountry $ effect "EFFECT_REMOVE_CORE_OF" country)
    , ("set_state_controller_to", readAs ReadCountry $ effect "EFFECT_SET_STATE_CONTROLLER_TO" country)
    , ("set_state_owner_to", readAs ReadCountry $ effect "EFFECT_SET_STATE_OWNER_TO" country)
    , ("transfer_state_to", readAs ReadCountry $ effect "EFFECT_TRANSFER_STATE_TO" country)
    , ("give_guarantee", readAs ReadCountry $ effect "EFFECT_GIVE_GUARANTEE" country)
    , ("give_military_access", readAs ReadCountry $ effect "EFFECT_GIVE_MILITARY_ACCESS" country)
    , ("give_market_access", readAs ReadCountry $ effect "EFFECT_MARKET_GIVE_MARKET_ACCESS" country)
    , ("send_embargo", readAs ReadCountry $ effect "EFFECT_SEND_EMBARGO" country)
    , ("break_embargo", readAs ReadCountry $ effect "EFFECT_BREAK_EMBARGO" country)
    , ("inherit_technology", readAs ReadCountry $ effect "EFFECT_INHERIT_TECHNOLOGY" country)
    , ("recall_volunteers_from", readAs ReadCountry $ effect "EFFECT_RECALL_VOLUNTEERS_FROM" country)
    , ("recall_attache", readAs ReadCountry $ effect "EFFECT_RECALL_ATTACHE" country)
    , ("end_exile", readAs ReadCountry $ effect "EFFECT_END_EXILE" country)
    , ("add_civil_war_target", readAs ReadCountry $ effect "EFFECT_ADD_CIVIL_WAR_TARGET" country)
    , ("create_faction", readAs ReadName $ effect "EFFECT_CREATE_FACTION" named)
    , ("set_state_name", readAs ReadName $ effect "EFFECT_SET_STATE_NAME" named)
    , ("set_state_category", readAs ReadName $ effect "EFFECT_SET_STATE_CATEGORY" [("CATEGORY", SlotName)])
    , ("activate_mission_tooltip", readAs ReadName $ effect "EFFECT_ACTIVATES_MISSION" named)
    , ("unlock_tactic", readAs ReadName $ effect "UNLOCK_TACTIC_EFFECT" named)
    , ("unlock_decision_category_tooltip", readAs ReadName $ effect "EFFECT_UNLOCK_DECISION_CATEGORY" named)
    , ("set_mio_name_key", readAs ReadName $ effect "EFFECT_MIO_SET_NAME_KEY" named)
      -- Releasing a country from the states we own or control frees it, the
      -- same as a plain release; it is not released as a puppet.
    , ("release", readAs ReadCountry $ effect "EFFECT_RELEASE_NATION" country)
    , ("release_on_controlled", readAs ReadCountry $ effect "EFFECT_RELEASE_NATION" country)
    , ("release_puppet", readAs ReadCountry $ effect "EFFECT_RELEASE_PUPPET" country)
    , ("release_puppet_on_controlled", readAs ReadCountry $ effect "EFFECT_RELEASE_PUPPET" country)
    , ("hold_election", readAs ReadCountry $ effect "POLITICS_HOLD_ELECTION" country)
      -- Numbers compared with > or <. The game's words for these are exact for
      -- the two strict comparisons. Under a NOT the game swaps to the other key,
      -- which is wrong at the number itself, so a denied comparison is in our
      -- words after the game's: not more than a number is at most it, and not
      -- less than it at least it. A number held in a variable keeps our own
      -- message, and one compared with =, which the game will not read for
      -- these, is written as script. Each entry gives, for each of the two
      -- comparisons, its key, the game's text for the key -- kept so that a
      -- rewording is noticed -- and our words for that comparison denied. Left
      -- out: faction_influence_ratio, whose
      -- game text says less than ours;
      -- num_of_civilian_factories_available_for_projects, whose game text reads
      -- as though the number could be used for projects;
      -- has_added_tension_amount, whose game text shows its number as a share
      -- of one (10 as 1000%) though vanilla writes it both as a share and in
      -- whole points; the strength ratios, whose game text says "or more" of a
      -- strict test; and the comparisons the engine words by shifting the
      -- number by one.
    , ("num_of_owned_factories", readAs (ReadComparison "more than" "fewer than" MsgNumOfOwnedFactoriesVar) $ comparedBy "NUMBER" []
            ("TRIGGER_NUM_OF_TOTAL_OWNED_FACTORIES_MORE_THAN", "More owned Factories than $NUMBER|H$", "At most $NUMBER|H$ owned Factories")
            ("TRIGGER_NUM_OF_TOTAL_OWNED_FACTORIES_LESS_THAN", "Fewer owned Factories than $NUMBER|H$", "At least $NUMBER|H$ owned Factories"))
    , ("num_of_controlled_factories", readAs (ReadComparison "more than" "fewer than" MsgNumOfControlledFactoriesVar) $ comparedBy "NUMBER" []
            ("TRIGGER_NUM_OF_TOTAL_CONTROLLED_FACTORIES_MORE_THAN", "More controlled Factories than $NUMBER|H$", "At most $NUMBER|H$ controlled Factories")
            ("TRIGGER_NUM_OF_TOTAL_CONTROLLED_FACTORIES_LESS_THAN", "Fewer controlled Factories than $NUMBER|H$", "At least $NUMBER|H$ controlled Factories"))
    , ("num_of_factories", readAs (ReadComparison "More" "Fewer" MsgNumOfFactoriesVar) $ comparedBy "NUMBER" []
            ("TRIGGER_NUM_OF_TOTAL_FACTORIES_MORE_THAN", "More Factories than $NUMBER|H$", "At most $NUMBER|H$ Factories")
            ("TRIGGER_NUM_OF_TOTAL_FACTORIES_LESS_THAN", "Fewer Factories than $NUMBER|H$", "At least $NUMBER|H$ Factories"))
    , ("num_of_civilian_factories", readAs (ReadComparison "More" "Fewer" MsgNumOfCivilianFactoriesVar) $ comparedBy "NUMBER" [("Civilian Factories", "Cics")]
            ("TRIGGER_NUM_OF_CIVILIAN_FACTORIES_MORE_THAN", "More Civilian Factories than $NUMBER|H$", "At most $NUMBER|H$ Civilian Factories")
            ("TRIGGER_NUM_OF_CIVILIAN_FACTORIES_LESS_THAN", "Fewer Civilian Factories than $NUMBER|H$", "At least $NUMBER|H$ Civilian Factories"))
    , ("num_of_available_civilian_factories", readAs (ReadComparison "more than" "fewer than" MsgNumOfAvailableCivilianFactoriesVar) $ comparedBy "NUMBER" [("Civilian Factories", "Cics")]
            ("TRIGGER_NUM_OF_AVAILABLE_CIVILIAN_FACTORIES_MORE_THAN", "More available Civilian Factories than $NUMBER|H$", "At most $NUMBER|H$ available Civilian Factories")
            ("TRIGGER_NUM_OF_AVAILABLE_CIVILIAN_FACTORIES_LESS_THAN", "Fewer available Civilian Factories than $NUMBER|H$", "At least $NUMBER|H$ available Civilian Factories"))
    , ("num_of_military_factories", readAs (ReadComparison "More" "Fewer" MsgNumOfMilitaryFactoriesVar) $ comparedBy "NUMBER" [("Military Factories", "Mics")]
            ("TRIGGER_NUM_OF_MILITARY_FACTORIES_MORE_THAN", "More Military Factories than $NUMBER|H$", "At most $NUMBER|H$ Military Factories")
            ("TRIGGER_NUM_OF_MILITARY_FACTORIES_LESS_THAN", "Fewer Military Factories than $NUMBER|H$", "At least $NUMBER|H$ Military Factories"))
    , ("num_of_naval_factories", readAs (ReadComparison "More" "Fewer" MsgNumOfNavalFactoriesVar) $ comparedBy "NUMBER" [("Naval Dockyards", "Nics")]
            ("TRIGGER_NUM_OF_NAVAL_FACTORIES_MORE_THAN", "More Naval Dockyards than $NUMBER|H$", "At most $NUMBER|H$ Naval Dockyards")
            ("TRIGGER_NUM_OF_NAVAL_FACTORIES_LESS_THAN", "Fewer Naval Dockyards than $NUMBER|H$", "At least $NUMBER|H$ Naval Dockyards"))
    , ("num_of_controlled_states", readAs (ReadComparison "more than" "fewer than" MsgNumOfControlledStatesVar) $ comparedBy "NUMBER" []
            ("TRIGGER_NUM_OF_CONTROLLED_STATES_MORE_THAN", "More controlled states than $NUMBER|H$", "At most $NUMBER|H$ controlled states")
            ("TRIGGER_NUM_OF_CONTROLLED_STATES_LESS_THAN", "Fewer controlled states than $NUMBER|H$", "At least $NUMBER|H$ controlled states"))
    , ("num_of_nukes", readAs (ReadComparison "more than" "fewer than" MsgNumOfNukesVar) $ comparedBy "NUMBER" []
            ("TRIGGER_NUM_OF_NUKES_MORE_THAN", "More Nukes than $NUMBER|H$", "At most $NUMBER|H$ Nukes")
            ("TRIGGER_NUM_OF_NUKES_LESS_THAN", "Fewer Nukes than $NUMBER|H$", "At least $NUMBER|H$ Nukes"))
    , ("has_manpower", readAs (ReadComparison "more than" "less than" MsgHasManpowerVar) $ comparedBy "NUMBER" [("Manpower", "manpower")]
            ("TRIGGER_HAS_MANPOWER_MORE_THAN", "More Manpower than $NUMBER|*H$", "At most $NUMBER|*H$ Manpower")
            ("TRIGGER_HAS_MANPOWER_LESS_THAN", "Less Manpower than $NUMBER|*H$", "At least $NUMBER|*H$ Manpower"))
    , ("has_political_power", readAs (ReadComparison "more than" "less than" MsgHasPoliticalPowerVar) $ comparedBy "NUMBER" [("Political Power", "political power")]
            ("TRIGGER_HAS_POLITICAL_POWER_MORE_THAN", "More Political Power than $NUMBER|H$", "At most $NUMBER|H$ Political Power")
            ("TRIGGER_HAS_POLITICAL_POWER_LESS_THAN", "Less Political Power than $NUMBER|H$", "At least $NUMBER|H$ Political Power"))
    , ("num_subjects", readAs (ReadComparison "more than" "fewer than" MsgNumSubjectsVar) $ comparedBy "COUNT" []
            ("TRIGGER_MORE_THAN_X_SUBJECTS", "More than $COUNT|Y$ Subject nations", "At most $COUNT|Y$ Subject nations")
            ("TRIGGER_LESS_THAN_X_SUBJECTS", "Fewer than $COUNT|Y$ Subject nations", "At least $COUNT|Y$ Subject nations"))
    , ("num_occupied_states", readAs (ReadComparison "more than" "fewer than" MsgNumOccupiedStatesVar) $ comparedBy "COUNT" []
            ("TRIGGER_MORE_THAN_X_OCCUPIED_STATES", "More than $COUNT|Y$ occupied enemy states", "At most $COUNT|Y$ occupied enemy states")
            ("TRIGGER_LESS_THAN_X_OCCUPIED_STATES", "Fewer than $COUNT|Y$ occupied enemy states", "At least $COUNT|Y$ occupied enemy states"))
    , ("num_tech_sharing_groups", readAs (ReadComparison "more than" "fewer than" MsgNumTechSharingGroupsVar) $ comparedBy "AMOUNT" []
            ("TRIGGER_HAS_TECH_GROUPS_MORE_THAN", "Member of more than $AMOUNT|Y$ Technology sharing groups", "Member of at most $AMOUNT|Y$ Technology sharing groups")
            ("TRIGGER_HAS_TECH_GROUPS_LESS_THAN", "Member of fewer than $AMOUNT|Y$ Technology sharing groups", "Member of at least $AMOUNT|Y$ Technology sharing groups"))
    , ("casualties", readAs (ReadComparison "more than" "fewer than" MsgCasualtiesVar) $ comparedBy "VALUE" []
            ("CASUALTIES_GREATER_THEN", "Has suffered more than $VALUE|Y$ casualties in the current wars", "Has suffered at most $VALUE|Y$ casualties in the current wars")
            ("CASUALTIES_LESS_THEN", "Has suffered fewer than $VALUE|Y$ casualties in the current wars", "Has suffered at least $VALUE|Y$ casualties in the current wars"))
    , ("longest_war_length", readAs (ReadComparison "more than" "less than" MsgLongestWarLengthVar) $ comparedBy "MONTHS" []
            ("TRIGGER_MORE_THAN_X_WAR_LENGTH", "Has been at war for more than $MONTHS|Y$ months", "Has been at war for at most $MONTHS|Y$ months")
            ("TRIGGER_LESS_THAN_X_WAR_LENGTH", "Has been at war for less than $MONTHS|Y$ months", "Has been at war for at least $MONTHS|Y$ months"))
    , ("threat", readAs (ReadComparison "more than" "less than" MsgThreatVar) $ comparedBy "THREAT" [("World Tension", "world tension")]
            ("TRIGGER_MORE_THAN_X_THREAT", "More than $THREAT|%Y0$ World Tension", "At most $THREAT|%Y0$ World Tension")
            ("TRIGGER_LESS_THAN_X_THREAT", "Less than $THREAT|%Y0$ World Tension", "At least $THREAT|%Y0$ World Tension"))
    , ("surrender_progress", readAs (ReadComparison "more than" "less than" MsgSurrenderProgressVar) $ comparedBy "PERCENTAGE" []
            ("TRIGGER_MORE_THAN_X_SURRENDER_PROGRESS", "More than $PERCENTAGE|%Y0$ surrender progress", "At most $PERCENTAGE|%Y0$ surrender progress")
            ("TRIGGER_LESS_THAN_X_SURRENDER_PROGRESS", "Less than $PERCENTAGE|%Y0$ surrender progress", "At least $PERCENTAGE|%Y0$ surrender progress"))
    , ("compare_autonomy_progress_ratio", readAs (ReadComparison "over" "under" MsgCompareAutonomyProgressRatioVar) $ comparedBy "VALUE" [("Autonomy", "autonomy")]
            ("TRIGGER_AUTONOMY_STATE_RATIO_GREATER_THAN", "Autonomy progress over $VALUE|H%$", "Autonomy progress of at most $VALUE|H%$")
            ("TRIGGER_AUTONOMY_STATE_RATIO_LESS_THAN", "Autonomy progress under $VALUE|H%$", "Autonomy progress of at least $VALUE|H%$"))
    , ("state_population", readAs (ReadComparison "more than" "less than" MsgStatePopulationVar) $ comparedBy "POPULATION" [("population", "pop")]
            ("TRIGGER_MORE_THAN_X_POPULATION", "Has more than $POPULATION$ state population", "Has at most $POPULATION$ state population")
            ("TRIGGER_LESS_THAN_X_POPULATION", "Has less than $POPULATION$ state population", "Has at least $POPULATION$ state population"))
    , ("faction_manifest_fulfillment", readAs (ReadComparison "more than" "less than" MsgFactionManifestFulfillmentVar) $ comparedBy "VALUE" []
            ("FACTION_MANIFEST_FULFILLMENT_MORE_THAN", "Faction manifest fulfillment is greater than $VALUE|%0H$", "Faction manifest fulfillment is at most $VALUE|%0H$")
            ("FACTION_MANIFEST_FULFILLMENT_LESS_THAN", "Faction manifest fulfillment is less than $VALUE|%0H$", "Faction manifest fulfillment is at least $VALUE|%0H$"))
    , ("faction_influence_rank", readAs (ReadComparison "lower than" "higher than" MsgFactionInfluenceRankVar) $ comparedBy "VALUE" []
            ("FACTION_INFLUENCE_RANK_MORE_THAN", "Faction influence rank is greater than $VALUE|H0$", "Faction influence rank is at most $VALUE|H0$")
            ("FACTION_INFLUENCE_RANK_LESS_THAN", "Faction influence rank is less than $VALUE|H0$", "Faction influence rank is at least $VALUE|H0$"))
    , ("average_stats", readAs (ReadComparison "more than" "less than" MsgAverageStatsVar) $ comparedBy "VALUE" []
            ("TRIGGER_AVERAGE_UNIT_LEADER_STAT_MORE_THAN", "Average stats over $VALUE|H$", "Average stats of at most $VALUE|H$")
            ("TRIGGER_AVERAGE_UNIT_LEADER_STAT_LESS_THAN", "Average stats under $VALUE|H$", "Average stats of at least $VALUE|H$"))
    , ("original_research_slots", readAs (ReadComparison "more than" "fewer than" MsgOriginalResearchSlotsVar) $ comparedBy "VALUE" []
            ("TRIGGER_MORE_THAN_ORIGINAL_RESEARCH_SLOTS", "Starts with more than $VALUE|H$ research slots", "Starts with at most $VALUE|H$ research slots")
            ("TRIGGER_LESS_THAN_ORIGINAL_RESEARCH_SLOTS", "Starts with fewer than $VALUE|H$ research slots", "Starts with at least $VALUE|H$ research slots"))
      -- A game rule and the option it is set to. Both go in as script names
      -- them wherever the game's localization has no name for them. A rule
      -- for one country's behaviour is named by that country's flag.
    , ("has_game_rule", entry $ polar
            (sentence "TRIGGER_HAS_GAME_RULE" [("RULE", SlotName), ("OPTION", SlotOption)])
            (sentence "TRIGGER_HAS_GAME_RULE_NOT" [("RULE", SlotName), ("OPTION", SlotOption)]))
      -- How far a subject answers to its overlord, named by the level's icon.
    , ("has_autonomy_state", entry $ polar
            (sentence "TRIGGER_HAS_AUTONOMY_STATE" named)
            (sentence "TRIGGER_HAS_NOT_AUTONOMY_STATE" named))
      -- Effects that take nothing to say what they do, or only a yes or a no.
      -- An agency made with a name of its own keeps our message, which gives
      -- the name. Left to our own messages: set_unit_organization, whose game
      -- text leaves out that the share is of what the unit has.
    , ("promote_leader", readAs ReadAlways $ effect "EFFECT_PROMOTE_LEADER" [])
    , ("demote_leader", readAs ReadAlways $ effect "EFFECT_DEMOTE_LEADER" [])
    , ("create_intelligence_agency", entry $ effect "EFFECT_CREATE_INTELLIGENCE_AGENCY" [])
    , ("set_demilitarized_zone", readAs ReadYesNo $ Toggle (Fixed (sentence "EFFECT_DEMILITARIZED_ZONE" [])) (Fixed (sentence "EFFECT_NOT_DEMILITARIZED_ZONE" [])))
      -- Joining and leaving a faction. The game names the faction where it
      -- has a name ("joins Axis"), which only a game being played can tell. The
      -- wiki's own focus pages mostly say whose faction it is instead, and so
      -- do these wherever the one country the effect stands in is known; the
      -- game's plain "joins faction" stands everywhere else.
    , ("add_to_faction", readAs ReadCountry $ Plain (ByKnown SlotScopeCountry
            (Fixed (override "EFFECT_ADD_TO_FACTION_NAME" [("COUNTRY", SlotCountry), ("FACTION", SlotScopeCountry)] Corrected
                { gameSays = "$COUNTRY|UY$ joins $FACTION|Y$."
                , weSay = "$COUNTRY|UY$ joins $FACTION$'s faction." }))
            (Fixed (sentence "EFFECT_ADD_TO_FACTION" country))))
    , ("remove_from_faction", readAs ReadCountry $ Plain (ByKnown SlotScopeCountry
            (Fixed (override "EFFECT_REMOVE_FROM_FACTION_NAME" [("COUNTRY", SlotCountry), ("FACTION", SlotScopeCountry)] Corrected
                { gameSays = "$COUNTRY|UY$ leaves $FACTION|Y$."
                , weSay = "$COUNTRY|UY$ leaves $FACTION$'s faction." }))
            (Fixed (sentence "EFFECT_REMOVE_FROM_FACTION" country))))
      -- An opinion of a country. The game has words for two things only, an
      -- opinion of at least a number and one of at most it, and takes whatever
      -- is not written with a @<@ for the first, an @=@ included; under a NOT
      -- it says the other of the two.
    , ("has_opinion", entry $ Compare
            { wMore = Fixed (opinion "TRIGGER_HAS_OPINION_AT_LEAST")
            , wLess = Fixed (opinion "TRIGGER_HAS_OPINION_AT_MOST")
            , wAtLeast = Just (Fixed (opinion "TRIGGER_HAS_OPINION_AT_LEAST"))
            , wAtMost = Just (Fixed (opinion "TRIGGER_HAS_OPINION_AT_MOST")) })
      -- A character, by the name the handler looks up.
    , ("has_character", entry $ polar
            (sentence "TRIGGER_HAS_CHARACTER" named)
            (sentence "TRIGGER_NOT_HAS_CHARACTER" named))
      -- Decisions and missions, named with their key behind them for whoever
      -- edits the page, and a special project named in a block.
    , ("activate_decision", entry $ effect "EFFECT_ACTIVATE_DECISION" named)
    , ("remove_decision", entry $ effect "EFFECT_REMOVE_DECISION" named)
    , ("remove_mission", entry $ effect "EFFECT_REMOVE_MISSION" named)
    , ("has_active_mission", entry $ namedBy "MISSION" "TRIGGER_HAS_ACTIVE_MISSION" "TRIGGER_HAS_NOT_ACTIVE_MISSION")
      -- The game has no other key for activating a mission, and the one error
      -- the effect has sits by the key for removing one.
    , ("activate_mission", entry $ effect "EFFECT_ACTIVATES_MISSION" named)
    , ("complete_special_project", entry $ effect "EFFECT_COMPLETE_SPECIAL_PROJECT" [("PROJECT", SlotName)])
      -- The game names the faction where it can, which a wiki page cannot.
    , ("add_faction_initiative", readAs ReadNumber $ effect "ADD_FACTION_INITIATIVE_EFFECT_NO_FACTION" [("AMOUNT", SlotNumber)])
      -- Effects whose game text says less than a sentence of ours would, taken
      -- all the same because the wiki's hand-written focus pages use the game's
      -- words for them: a research slot, an organization's size, and a state's
      -- compliance and resistance. The game writes the share into the last
      -- four itself before its text is filled in, which leaves the placeholder
      -- no format to go by, so the format is ours: a change signed, to one
      -- place, and coloured by whether it is good news for the occupier; a
      -- share set written whole, with the percent sign the game puts on.
    , ("add_research_slot", readAs ReadNumber $ effect "EFFECT_ADD_RESEARCH_SLOT" [("COUNT", SlotNumber)])
    , ("add_mio_size", readAs ReadNumber $ Plain (ByNumber SlotNumber
            [(1, sentence "EFFECT_MIO_ADD_SIZE_SINGULAR" amount)]
            (sentence "EFFECT_MIO_ADD_SIZE_PLURAL" amount)))
    , ("add_compliance", readAs ReadNumber $ Plain (Fixed (override "EFFECT_ADD_COMPLIANCE" [("VALUE", SlotNumber)] Corrected
            { gameSays = "Compliance: $VALUE$.", weSay = "Compliance: $VALUE|+=1%%$." })))
    , ("add_resistance", readAs ReadNumber $ Plain (Fixed (override "EFFECT_ADD_RESISTANCE" [("VALUE", SlotNumber)] Corrected
            { gameSays = "Resistance: $VALUE$.", weSay = "Resistance: $VALUE|-=1%%$." })))
    , ("set_compliance", readAs ReadNumber $ Plain (Fixed (override "EFFECT_SET_COMPLIANCE" [("VALUE", SlotNumber)] Corrected
            { gameSays = "Set Compliance: $VALUE|H$.", weSay = "Set Compliance: $VALUE|H0%%$." })))
    , ("set_resistance", readAs ReadNumber $ Plain (Fixed (override "EFFECT_SET_RESISTANCE" [("VALUE", SlotNumber)] Corrected
            { gameSays = "Set Resistance: $VALUE|H$.", weSay = "Set Resistance: $VALUE|H0%%$." })))
      -- A leader taken prisoner, by the country named.
    , ("capture_by", readAs ReadCountry $ effect "EFFECT_CAPTURE_GENERAL" [("COUNTRY_NAME_DEF", SlotCountry)])
      -- The shine a focus is drawn with in the tree.
    , ("activate_shine_on_focus", readAs ReadFocus $ effect "EFFECT_ACTIVATE_SHINE" focus)
    , ("deactivate_shine_on_focus", readAs ReadFocus $ effect "EFFECT_DEACTIVATE_SHINE" focus)
      -- The game's words for a focus without the shine leave out the "not",
      -- and so say that it has it.
    , ("has_shine_effect_on_focus", readAs ReadFocus $ polar
            (sentence "TRIGGER_HAS_SHINE_EFFECT_ON_FOCUS" focus)
            (override "TRIGGER_HAS_NOT_SHINE_EFFECT_ON_FOCUS" focus Corrected
                { gameSays = "Has shine effect $FOCUS|H$"
                , weSay = "Does not have shine effect on $FOCUS|H$" }))
      -- Things named by a lookup of their own: an agency upgrade by its link, an
      -- organization by its name, an order of battle by its file.
    , ("has_done_agency_upgrade", entry $ polar
            (sentence "TRIGGER_HAS_COMPLETED_AGENCY_UPGRADE" upgrade)
            (sentence "TRIGGER_HAS_NOT_COMPLETED_AGENCY_UPGRADE" upgrade))
    , ("upgrade_intelligence_agency", entry $ effect "EFFECT_UPGRADE_INTELLIGENCE_AGENCY" upgrade)
    , ("is_military_industrial_organization", entry $ polar
            (sentence "TRIGGER_MIO_IS_MIO" named)
            (sentence "TRIGGER_MIO_NOT_IS_MIO" named))
    , ("load_oob", readAs ReadScriptName $ effect "EFFECT_LOAD_OOB" named)
      -- Numbers set or added, written with the number outright. A leader's
      -- skills are coloured by whether they go up or down.
    , ("set_political_power", readAs ReadNumber $ Plain (Fixed (statAmount "POLITICS_SET_POLITICAL_POWER" "Political Power" "Political Power")))
    , ("set_stability", readAs ReadNumber $ Plain (Fixed (statAmount "EFFECT_SET_STABILITY" "Stability" "Stability")))
    , ("set_war_support", readAs ReadNumber $ Plain (Fixed (statAmount "EFFECT_SET_WAR_SUPPORT" "War Support" "War Support")))
    , ("add_attack", readAs ReadNumber $ effect "ADD_ATTACK_SKILL" [("NUM", SlotNumber)])
    , ("add_defense", readAs ReadNumber $ effect "ADD_DEFENSE_SKILL" [("NUM", SlotNumber)])
    , ("add_planning", readAs ReadNumber $ effect "ADD_PLANNING_SKILL" [("NUM", SlotNumber)])
    , ("add_logistics", readAs ReadNumber $ effect "ADD_LOGISTICS_SKILL" [("NUM", SlotNumber)])
    , ("add_maneuver", readAs ReadNumber $ effect "ADD_MANEUVER_SKILL" [("NUM", SlotNumber)])
    , ("add_coordination", readAs ReadNumber $ effect "ADD_COORDINATION_SKILL" [("NUM", SlotNumber)])
    , ("add_skill_level", readAs ReadNumber $ effect "ADD_SKILL_LEVEL" [("NUM", SlotNumber)])
    , ("add_divisional_commander_xp", readAs ReadNumber $ effect "ADD_DIVISIONAL_COMMANDER_XP" amount)
    , ("set_research_slots", readAs ReadNumber $ effect "EFFECT_SET_RESEARCH_SLOTS" [("COUNT", SlotNumber)])
      -- The game colours the share the stockpile is cut to by its sign, and
      -- so shows any cut in green, as good news; ours only picks it out.
    , ("set_equipment_fraction", readAs ReadNumber $ Plain (Fixed (override "EFFECT_EQUIPMENT_FRACTION" amount Corrected
            { gameSays = "Modify all equipment by $VAL|+0%$."
            , weSay = "Modify all equipment by $VAL|H0%$." })))
    , ("add_mio_funds", readAs ReadNumber $ effect "EFFECT_MIO_ADD_FUNDS" amount)
    , ("add_mio_funds_gain_factor", readAs ReadNumber $ effect "EFFECT_MIO_ADD_FUNDS_GAIN_FACTOR" amount)
    , ("add_mio_research_bonus", readAs ReadNumber $ effect "EFFECT_MIO_ADD_RESEARCH_BONUS" amount)
    , ("add_mio_design_team_assign_cost", readAs ReadNumber $ effect "EFFECT_MIO_ADD_RESEARCH_ASSIGN_COST" amount)
    , ("add_cic", readAs (ReadNumberOrVar MsgAddCicVar) $ effect "EFFECT_ADD_CIC" amount)
    , ("add_legitimacy", readAs (ReadNumberOrVar MsgAddLegitimacyVar) $ effect "EFFECT_ADD_LEGITIMACY" amount)
      -- A unit leader's own id, and one among a country's leaders.
    , ("has_id", readAs ReadNumber $ polar
            (sentence "TRIGGER_HAS_ID" [("ID", SlotNumber)])
            (sentence "TRIGGER_HAS_NOT_ID" [("ID", SlotNumber)]))
    , ("has_unit_leader", readAs ReadNumber $ polar
            (sentence "TRIGGER_HAS_UNIT_LEADER" [("ID", SlotNumber)])
            (sentence "TRIGGER_HAS_NOT_UNIT_LEADER" [("ID", SlotNumber)]))
      -- Numbers compared in a line the game makes up of several keys. Where the
      -- game writes the number its own way before putting it in, it is written
      -- here in the format given, except that a share keeps what decimals it
      -- has where the game would round it to a whole percent. The fuel ratio
      -- the game writes to two places. A few of the game's words for what is
      -- compared were written for another line and are trimmed to fit this
      -- one: the fuel ratio's end in a colon, for a line that gives the ratio
      -- after them; the days since a bombing keep their capital after the
      -- number; and the researched technologies go on to give the count a
      -- country has in the game being played, which a wiki page has none of.
    , ("has_stability", readAs (ReadComparison "more than" "less than" MsgHasStabilityVar) $ amountOf (SlotNumberAs "%") (label "STABILITY_TRIGGER") [("Stability", "stability")])
    , ("has_war_support", readAs (ReadComparison "more than" "less than" MsgHasWarSupportVar) $ amountOf (SlotNumberAs "%") (label "WAR_SUPPORT_TRIGGER") [("War Support", "war support")])
    , ("has_bombing_war_support", readAs (ReadComparison "more than" "less than" MsgHasBombingWarSupportVar) $ amountOf (SlotNumberAs "%") (label "BOMBING_WAR_SUPPORT_TRIGGER") [("War Support", "war support")])
    , ("has_casualties_war_support", readAs (ReadComparison "more than" "less than" MsgHasCasualtiesWarSupportVar) $ amountOf (SlotNumberAs "%") (label "CASUALTIES_WAR_SUPPORT_TRIGGER") [("War Support", "war support")])
    , ("has_convoys_war_support", readAs (ReadComparison "more than" "less than" MsgHasConvoysWarSupportVar) $ amountOf (SlotNumberAs "%") (label "CONVOYS_WAR_SUPPORT_TRIGGER") [("War Support", "war support")])
    , ("fuel_ratio", readAs (ReadComparison "more than" "less than" MsgFuelRatioVar) $ amountOf (SlotNumberAs "%2")
            (override "TRIGGER_FUEL_RATIO" [] Corrected { gameSays = "Fuel Ratio: ", weSay = "Fuel Ratio" })
            [])
    , ("has_legitimacy", readAs (ReadComparison "more than" "less than" MsgHasLegitimacyVar) $ amountOf SlotNumber (label "TRIGGER_LEGITIMACY") [])
    , ("has_fuel", readAs (ReadComparison "more than" "less than" MsgHasFuelVar) $ amountOf SlotNumber (label "FUEL") [])
    , ("command_power", readAs (ReadComparison "more than" "less than" MsgCommandPowerVar) $ amountOf SlotNumber (label "TRIGGER_COMMAND_POWER") [("Command Power", "command power")])
    , ("political_power_daily", readAs (ReadComparison "more than" "less than" MsgPoliticalPowerDailyVar) $ amountOf SlotNumber (label "TRIGGER_POLITICAL_POWER_DAILY") [("Political Power", "political power")])
    , ("political_power_growth", readAs (ReadComparison "more than" "less than" MsgPoliticalPowerGrowthVar) $ amountOf SlotNumber (label "POLITICAL_POWER_GROWTH") [("Political power", "political power")])
    , ("unit_organization", readAs (ReadComparison "more than" "less than" MsgUnitOrganizationVar) $ amountOf SlotNumber (label "TRIGGER_UNIT_ORGANIZATION") [])
    , ("num_divisions", readAs (ReadComparison "more than" "fewer than" MsgNumDivisionsVar) $ amountOf SlotNumber (label "TRIGGER_DIVISIONS") [])
    , ("num_of_operatives", readAs (ReadComparison "more than" "fewer than" MsgNumOfOperativesVar) $ amountOf SlotNumber (label "TRIGGER_NUM_OF_OPERATIVES") [])
    , ("agency_upgrade_number", readAs (ReadComparison "more than" "fewer than" MsgAgencyUpgradesVar) $ amountOf SlotNumber (label "TRIGGER_AGENCY_UPGRADE_NUMBER") [])
    , ("manpower_per_military_factory", readAs (ReadComparison "more than" "less than" MsgManpowerPerMilitaryFactoryVar) $ amountOf SlotNumber (label "TRIGGER_MANPOWER_PER_FACTORY") [])
    , ("days_since_last_strategic_bombing", readAs (ReadComparison "more than" "fewer than" MsgDaysSinceLastStrategicBombingVar) $ amountOf SlotNumber
            (override "TRIGGER_NUM_DAYS_SINCE_LAST_STRATEGIC_BOMBING" [] Corrected
                { gameSays = "Days since last strategic bombing"
                , weSay = "days since last strategic bombing" })
            [])
    , ("num_researched_technologies", readAs (ReadComparison "more than" "fewer than" MsgNumResearchedTechnologiesVar) $ amountOf SlotNumber
            (override "TRIGGER_NUM_RESEARCHED_TECHS" [] Corrected
                { gameSays = "researched technologies (Current: §Y[?num_researched_technologies]§!)"
                , weSay = "researched technologies" })
            [])
    , ("amount_research_slots", readAs (ReadComparison "more than" "less than" MsgAmountResearchSlotsVar) $ comparedIn $ \word -> ByNumber SlotNumber
            [(1, amountLine SlotNumber (label "TRIGGER_RESEARCH_SLOTS_SINGULAR") [] word)]
            (amountLine SlotNumber (label "TRIGGER_RESEARCH_SLOTS_PLURAL") [] word))
    , ("has_air_experience", readAs (ReadComparison "more than" "less than" MsgHasAirExperienceVar) $ experience "AIR_EXPERIENCE" [("Air Experience", "air exp")])
    , ("has_army_experience", readAs (ReadComparison "more than" "less than" MsgHasArmyExperienceVar) $ experience "ARMY_EXPERIENCE" [("Army Experience", "army exp")])
    , ("has_navy_experience", readAs (ReadComparison "more than" "less than" MsgHasNavyExperienceVar) $ experience "NAVY_EXPERIENCE" [("Navy Experience", "navy exp")])
    , ("compliance", readAs (ReadComparison "more than" "less than" MsgComplianceVar) $ valueOf (SlotNumberAs "%%") (label "TRIGGER_COMPLIANCE") [])
    , ("resistance", readAs (ReadComparison "more than" "less than" MsgResistanceVar) $ valueOf (SlotNumberAs "%%") (label "TRIGGER_RESISTANCE") [])
    , ("skill", readAs (ReadComparison "more than" "less than" MsgSkillVar) $ valueOf SlotNumber (label "TRIGGER_COMPARE_LEVEL") [])
    , ("has_mio_size", readAs (ReadComparison "more than" "less than" MsgHasMioSizeVar) $ valueOf SlotNumber (label "TRIGGER_MIO_CURRENT_SIZE") [])
      -- The same, for a block naming what the number is of.
    , ("has_collaboration", entry $ valueOf (SlotNumberAs "%") (sentence "TRIGGER_COLLABORATION_RATIO" country) [])
    , ("core_compliance", entry $ valueOf (SlotNumberAs "%%") (sentence "TRIGGER_CORE_COMPLIANCE" [("OCCUPPIED", SlotCountry)]) [])
    , ("core_resistance", entry $ valueOf (SlotNumberAs "%%") (sentence "TRIGGER_CORE_RESISTANCE" [("OCCUPPIED", SlotCountry)]) [])
      -- Script counts these casualties in thousands, which the game's words
      -- leave out.
    , ("casualties_inflicted_by", entry $ amountOf SlotNumber
            (override "TRIGGER_CASUALTIES_INFLICTED_BY" [("OPPONENT", SlotCountry)] Corrected
                { gameSays = "Casualties inflicted by $OPPONENT|H$"
                , weSay = "thousand casualties inflicted by $OPPONENT|H$" })
            [])
    , ("non_damaged_building_level", entry $ amountOf SlotNumber (sentence "NON_DAMAGED_TYPE" [("TYPE", SlotName)]) [])
      -- Statements worded by us alone, with no key of the game's behind them:
      -- ones the game has no words for, and ones whose game text a wiki page
      -- cannot use because it says less than the reader
      -- needs -- that an advisor is hired, that an army is a single one. They
      -- stand here so that the same readers read them as read everything else.
      -- Conditions written yes or no:
    , ("advisor_can_be_fired", readAs ReadYesNo $ oursYesNo "May be dismissed from their advisor post" "May ''not'' be dismissed from their advisor post")
    , ("is_leading_army", readAs ReadYesNo $ oursYesNo "Is leading a single army" "Is ''not'' leading a single army")
    , ("is_political_advisor", readAs ReadYesNo $ oursYesNo "Is hired as a political advisor" "Is ''not'' hired as a political advisor")
    , ("is_army_chief", readAs ReadYesNo $ oursYesNo "Is hired as an army chief" "Is ''not'' hired as an army chief")
    , ("is_air_chief", readAs ReadYesNo $ oursYesNo "Is hired as an air chief" "Is ''not'' hired as an air chief")
    , ("is_dynamic_country", readAs ReadYesNo $ oursYesNo "Is a dynamically created country" "Is ''not'' a dynamically created country")
    , ("has_border_war", readAs ReadYesNo $ oursYesNo "Is in a border war" "Is ''not'' in a border war")
    , ("is_country_leader", readAs ReadYesNo $ oursYesNo "Is the country leader" "Is ''not'' the country leader")
    , ("is_island_state", readAs ReadYesNo $ oursYesNo "Is an island state" "Is ''not'' an island state")
    , ("is_in_home_area", readAs ReadYesNo $ oursYesNo "Has a direct land connection to the owner's capital" "Does ''not'' have a direct land connection to the owner's capital")
    , ("is_locked", readAs ReadYesNo $ oursYesNo "The template is locked" "The template is ''not'' locked")
    , ("is_tutorial", readAs ReadYesNo $ oursYesNo "The tutorial is running" "The tutorial is ''not'' running")
      -- The game has no key for this one: it writes these words of its own,
      -- in English whatever the language.
    , ("is_debug", readAs ReadYesNo $ oursYesNo "Game is in debug mode" "Game is not in debug mode")
    , ("is_historical_focus_on", readAs ReadYesNo $ oursYesNo "Historical Focus is '''on'''" "Historical Focus is '''off'''")
      -- Effects that turn something on or off:
    , ("set_border_war", readAs ReadYesNo $ Toggle (Fixed (sentence "EFFECT_BORDER_WAR" [])) (Fixed (sentence "EFFECT_END_BORDER_WAR" [])))
      -- The game names the faction screen's tab in the line it writes for
      -- locking or unlocking it.
    , ("set_faction_research_unlocked", readAs ReadYesNo $ factionTab "FACTION_ACCESS_TAB_REASEARCH")
    , ("set_faction_military_unlocked", readAs ReadYesNo $ factionTab "FACTION_ACCESS_TAB_MILITARY")
    , ("has_faction_research_unlocked", readAs ReadYesNo $ hasFactionTab "FACTION_ACCESS_TAB_REASEARCH")
    , ("has_faction_military_unlocked", readAs ReadYesNo $ hasFactionTab "FACTION_ACCESS_TAB_MILITARY")
      -- Effects that take nothing to say what they do:
    , ("drop_cosmetic_tag", readAs ReadAlways $ Plain (Fixed (ours "Remove cosmetic tag" [])))
    , ("kill_country_leader", readAs ReadAlways $ Plain (Fixed (ours "Kill the current country leader" [])))
    , ("retire_country_leader", readAs ReadAlways $ Plain (Fixed (ours "Retire the current country leader" [])))
    , ("reserve_dynamic_country", readAs ReadAlways $ Plain (Fixed (ours "Keep this country in play rather than letting the game do away with it" [])))
    , ("remove_unit_leader_role", readAs ReadAlways $ Plain (Fixed (ours "Stops serving as a unit leader" [])))
      -- Effects that take a number:
    , ("random_select_amount", readAs ReadNumber $ Plain (Fixed (ours "Only $VAL|H$ of them, picked at random" amount)))
    , ("harm_operative_leader", readAs ReadNumber $ Plain (Fixed (ours "The operative is harmed by $VAL|H$" amount)))
      -- Conditions on a country named in them, and effects on one:
      -- The game looks up keys for lend-lease that have no text in any
      -- language, so the key itself is what it shows.
    , ("is_lend_leasing", readAs ReadCountry $ polar
            (override "TRIGGER_IS_LEND_LEASING" country Unworded { weSay = "Is lend-leasing to $COUNTRY$" })
            (override "TRIGGER_IS_NOT_LEND_LEASING" country Unworded { weSay = "Is ''not'' lend-leasing to $COUNTRY$" }))
    , ("captured_by", readAs ReadCountry $ polar (ours "Is a prisoner of $COUNTRY$" country) (ours "Is ''not'' a prisoner of $COUNTRY$" country))
    , ("change_tag_from", readAs ReadCountry $ effect "CHANGE_TAG_EFFECT" country)
    , ("copy_tag", readAs ReadCountry $ Plain (Fixed (ours "Take on the appearance of $COUNTRY$" country)))
    , ("add_nationality", readAs ReadCountry $ Plain (Fixed (ours "Operative gains $COUNTRY$ nationality" country)))
      -- Named things the game does have words for:
    , ("occupation_law", readAs ReadName $ namedBy "MODIFIER" "TRIGGER_OCCUPATION_LAW" "TRIGGER_OCCUPATION_LAW_NOT")
    , ("has_design_based_on", readAs ReadName $ namedBy "ARCHETYPE" "TRIGGER_HAS_DESIGN_BASED_ON" "TRIGGER_HAS_NOT_DESIGN_BASED_ON")
    , ("set_grand_doctrine", readAs ReadName $ effect "SET_GRAND_DOCTRINE_EFFECT" named)
    , ("set_sub_doctrine", readAs ReadName $ effect "SET_SUB_DOCTRINE_EFFECT" named)
      -- Statements of ours that name something by its localized name. The game
      -- has words for some of them, which open with whoever the scope is --
      -- a leader, a country, a faction -- where the reader has only the name
      -- the script gives.
    , ("has_country_leader_with_trait", readAs ReadName $ polar (ours "Has leader with the trait ''“$NAME$”''" named) (ours "Does ''not'' have leader with the trait ''“$NAME$”''" named))
    , ("is_character", readAs ReadName $ polar (ours "Is ''“$NAME$”''" named) (ours "Is ''not'' ''“$NAME$”''" named))
    , ("has_template_majority_unit", readAs ReadName $ polar (ours "Has a division template mostly made up of ''$NAME$''" named) (ours "Does ''not'' have a division template mostly made up of ''$NAME$''" named))
      -- The key is the division's: the game's errors for it speak of an
      -- army, and it is named the way division_has_battalion_in_template's is.
    , ("division_has_majority_template", readAs ReadName $ namedBy "TYPE" "TRIGGER_UNIT_HAS_TEMPLATE_MAJORITY" "TRIGGER_UNIT_HAS_NOT_TEMPLATE_MAJORITY")
    , ("has_completed_faction_goal", readAs ReadName $ polar (ours "The faction has completed the goal ''“$NAME$”''" named) (ours "The faction has ''not'' completed the goal ''“$NAME$”''" named))
    , ("has_country_leader_ideology", readAs ReadName $ polar (ours "Is led by a leader following ''$NAME$''" named) (ours "Is ''not'' led by a leader following ''$NAME$''" named))
    , ("has_ideology", readAs ReadName $ polar (ours "Follows the ''$NAME$'' ideology" named) (ours "Does ''not'' follow the ''$NAME$'' ideology" named))
    , ("has_ideology_group", readAs ReadName $ polar (ours "Leads a party of the ''$NAME$'' ideology" named) (ours "Does ''not'' lead a party of the ''$NAME$'' ideology" named))
    , ("is_character_slot", readAs ReadName $ polar (ours "Is hired as ''$NAME$''" named) (ours "Is ''not'' hired as ''$NAME$''" named))
    , ("has_advisor_role", readAs ReadName $ polar (ours "Is hired as ''$NAME$''" named) (ours "Is ''not'' hired as ''$NAME$''" named))
    , ("has_subdoctrine_in_track", readAs ReadName $ polar
            (sentence "TRACK_HAS_SUBDOCTRINE_TRIGGER" named)
            (sentence "TRACK_HAS_NOT_SUBDOCTRINE_TRIGGER" named))
    , ("set_faction_name", readAs ReadName $ Plain (Fixed (ours "Rename the faction to '''$NAME$'''" named)))
    , ("retire_ideology_leader", readAs ReadName $ Plain (Fixed (ours "The leader of the ''$NAME$'' party retires" named)))
    , ("kill_ideology_leader", readAs ReadName $ Plain (Fixed (ours "The leader of the ''$NAME$'' party is killed, and the next in line takes their place" named)))
    , ("set_occupation_law", readAs ReadName $ Plain (Fixed (ours "Set the occupation law to ''$NAME$''" named)))
    , ("set_occupation_law_where_available", readAs ReadName $ Plain (Fixed (ours "Set the occupation law to ''$NAME$'' wherever it is available" named)))
    , ("set_faction_rule", readAs ReadName $ Plain (Fixed (ours "Set the faction rule ''“$NAME$”''" named)))
    , ("add_faction_goal", readAs ReadName $ Plain (Fixed (ours "The faction gains the goal ''“$NAME$”''" named)))
    , ("set_faction_manifest", readAs ReadName $ Plain (Fixed (ours "The faction manifest becomes ''“$NAME$”'', replacing whatever it was" named)))
      -- The same, where the name is looked up a way of its own by a handler in
      -- "HOI4.Common": a sharing group under its key with @_name@ after it, and
      -- an opinion modifier left to the wiki's template.
    , ("is_in_tech_sharing_group", entry $ polar (ours "Is in the technology sharing group ''“$NAME$”''" named) (ours "Is ''not'' in the technology sharing group ''“$NAME$”''" named))
    , ("has_opinion_modifier", entry $ polar (ours "Has opinion modifier {{opinion|$NAME$|0}}" named) (ours "Does ''not'' have opinion modifier {{opinion|$NAME$|0}}" named))
      -- Statements of ours about something script names and no reader of the
      -- wiki ever sees named: a variable, an event target, a cosmetic tag.
    , ("has_focus_tree", readAs ReadScriptName $ polar (ours "Has the focus tree $NAME$" named) (ours "Does ''not'' have the focus tree $NAME$" named))
    , ("has_cosmetic_tag", readAs ReadScriptName $ polar (ours "Has cosmetic tag $NAME$" named) (ours "Does ''not'' have cosmetic tag $NAME$" named))
    , ("has_event_target", readAs ReadScriptName $ polar (ours "Has saved the event target $NAME$" named) (ours "Has ''not'' saved the event target $NAME$" named))
    , ("has_variable", readAs ReadScriptName $ polar (ours "Has variable $NAME$" named) (ours "Does ''not'' have variable $NAME$" named))
    , ("save_event_target_as", readAs ReadScriptName $ Plain (Fixed (ours "Save as event target named $NAME$" named)))
    , ("save_global_event_target_as", readAs ReadScriptName $ Plain (Fixed (ours "Save as global event target named $NAME$" named)))
    , ("clear_global_event_target", readAs ReadScriptName $ Plain (Fixed (ours "Clear the global event target $NAME$" named)))
    , ("clear_array", readAs ReadScriptName $ Plain (Fixed (ours "Empty the array $NAME$" named)))
    , ("clear_temp_array", readAs ReadScriptName $ Plain (Fixed (ours "Empty the temporary array $NAME$" named)))
    , ("round_variable", readAs ReadScriptName $ Plain (Fixed (ours "Round variable $NAME$" named)))
    , ("round_temp_variable", readAs ReadScriptName $ Plain (Fixed (ours "Round temporary variable $NAME$" named)))
    , ("clear_variable", readAs ReadScriptName $ Plain (Fixed (ours "Clear variable $NAME$" named)))
      -- Statements written as a block of fields.
    , ("white_peace", readAs (ReadBlock (Just "tag") [Field "tag" FieldCountry, Field "message" FieldUnsaid]) $
            effect "EFFECT_WHITE_PEACE_WITH" [("COUNTRY", SlotField "tag")])
      -- The game has no words for the navy going over to a government in exile.
    , ("transfer_navy", readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "is_government_in_exile" FieldFlag]) $
            Plain (ByKnown (SlotField "is_government_in_exile")
                (Fixed (ours "Transfer the entire navy to $COUNTRY$ as a government in exile" [("COUNTRY", SlotField "target")]))
                (Fixed (sentence "EFFECT_TRANSFER_NAVY" [("COUNTRY", SlotField "target")]))))
    , ("has_wargoal_against", readAs (ReadBlock (Just "target") [Field "target" FieldCountry, Field "type" FieldName]) $ Polar
            (Just (ByKnown (SlotField "type")
                (Fixed (warGoal (sentence "TRIGGER_HAS_WARGOAL_OF_TYPE_AGAINST" [("TYPE", SlotField "type"), ("COUNTRY", SlotField "target")])))
                (Fixed (warGoal (sentence "TRIGGER_HAS_WARGOAL_AGAINST" [("COUNTRY", SlotField "target")])))))
            (Just (ByKnown (SlotField "type")
                (Fixed (warGoal (sentence "TRIGGER_HAS_NOT_WARGOAL_OF_TYPE_AGAINST" [("TYPE", SlotField "type"), ("COUNTRY", SlotField "target")])))
                (Fixed (warGoal (sentence "TRIGGER_HAS_NOT_WARGOAL_AGAINST" [("COUNTRY", SlotField "target")]))))))
    , ("is_power_balance_side_active", readAs (ReadBlock Nothing [Field "id" FieldName, Field "side" FieldName]) $ polar
            (sentence "TRIGGER_POWER_BALANCE_SIDE_ACTIVE" [("SIDE", SlotField "side"), ("POWER_BALANCE", SlotField "id")])
            (sentence "TRIGGER_POWER_BALANCE_SIDE_NOT_ACTIVE" [("SIDE", SlotField "side"), ("POWER_BALANCE", SlotField "id")]))
    , ("has_core_occupation_modifier", readAs (ReadBlock Nothing [Field "occupied_country_tag" FieldCountry, Field "modifier" FieldName]) $ polar
            (sentence "TRIGGER_HAS_CORE_OCCUPATION_MODIFIER" [("MODIFIER", SlotField "modifier"), ("OCCUPIED_COUNTRY", SlotField "occupied_country_tag")])
            (sentence "TRIGGER_HAS_NOT_CORE_OCCUPATION_MODIFIER" [("MODIFIER", SlotField "modifier"), ("OCCUPIED_COUNTRY", SlotField "occupied_country_tag")]))
    , ("add_faction_goal_slot", readAs (ReadBlock Nothing [Field "category" FieldName, Field "value" FieldNumber]) $
            effect "FACTION_ADD_EXTRA_GOAL_SLOT_NO_FACTION" [("VAL", SlotField "value"), ("CATEGORY", SlotField "category")])
    , ("become_exiled_in", readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "legitimacy" FieldNumber]) $ Plain (Fixed
            (ours "Becomes a '''Government in Exile''' in $COUNTRY$ with '''$VAL$''' legitimacy" [("COUNTRY", SlotField "target"), ("VAL", SlotField "legitimacy")])))
      -- Scientists and special projects. The game keeps its words for these in
      -- a file of their own, under keys that do not open with EFFECT or
      -- TRIGGER as the rest do.
    , ("add_scientist_level", readAs (ReadBlock Nothing [Field "specialization" FieldName, Field "level" FieldNumber]) $
            effect "SCIENTIST_ADD_LEVEL_SPECIALIZATION_EFFECT" [("LEVELS", SlotField "level"), specialization])
    , ("add_scientist_xp", readAs (ReadBlock Nothing [Field "specialization" FieldName, Field "experience" FieldNumber]) $
            effect "SCIENTIST_ADD_XP_SPECIALIZATION_EFFECT" [("XP", SlotField "experience"), specialization])
    , ("add_scientist_trait", readAs ReadName $ effect "SCIENTIST_ADD_TRAIT_EFFECT" [("TRAIT_NAME", SlotName)])
    , ("has_scientist_specialization", readAs ReadName $
            namedBy "SPECIALIZATION" "HAS_SCIENTIST_WITH_SKILL_IN_SPECIALIZATION" "NOT_HAS_SCIENTIST_WITH_SKILL_IN_SPECIALIZATION")
      -- The game writes the whole of this line in green or in red, by whether
      -- the country has the points as the player looks at it.
    , ("has_breakthrough_points", readAs (ReadBlock Nothing [Field "specialization" FieldName, Field "value" FieldNumber]) $ polar
            (override "BREAKTHROUGH_POINTS_TRIGGER_ENOUGH_POINTS" [("AMOUNT", SlotField "value"), specialization] Corrected
                { gameSays = "§GHas at least $AMOUNT$ breakthrough points in $SPECIALIZATION$§!"
                , weSay = "Has at least $AMOUNT$ breakthrough points in $SPECIALIZATION$" })
            (override "BREAKTHROUGH_POINTS_TRIGGER_NOT_ENOUGH_POINTS" [("AMOUNT", SlotField "value"), specialization] Corrected
                { gameSays = "§RDoes not have $AMOUNT$ breakthrough points in $SPECIALIZATION$§!"
                , weSay = "Does not have $AMOUNT$ breakthrough points in $SPECIALIZATION$" }))
    , ("add_breakthrough_points", breakthrough "ADD_BREAKTHROUGH_POINTS_EFFECT_DESC" "ADD_BREAKTHROUGH_POINTS_EFFECT_SPECIALIZATION"
            "Every specialization: $AMOUNT|G$")
    , ("add_breakthrough_progress", breakthrough "ADD_BREAKTHROUGH_PROGRESS_EFFECT_DESC" "ADD_BREAKTHROUGH_PROGRESS_EFFECT_SPECIALIZATION"
            "Every specialization: $AMOUNT|2%G$")
      -- The game's words for these name what the statement stands in. Where
      -- that is a place or the thing acted on, and one such is known to stand
      -- there, they are written as they are; where it could be any of several,
      -- they are written without it.
    , ("can_construct_building", entry $ Polar
            (Just (ByKnown SlotScopeState
                (Fixed (sentence "CAN_CONSTRUCT_BUILDING_IN_STATE" [("BUILDING", SlotName), ("STATE", SlotScopeState)]))
                (Fixed (override "CAN_CONSTRUCT_BUILDING_IN_STATE" [("BUILDING", SlotName)] Corrected
                    { gameSays = "Can construct a $BUILDING|Y$ in $STATE|Y$", weSay = "Can have a $BUILDING|Y$ built in it" }))))
            (Just (ByKnown SlotScopeState
                (Fixed (sentence "NOT_CAN_CONSTRUCT_BUILDING_IN_STATE" [("BUILDING", SlotName), ("STATE", SlotScopeState)]))
                (Fixed (override "NOT_CAN_CONSTRUCT_BUILDING_IN_STATE" [("BUILDING", SlotName)] Corrected
                    { gameSays = "Can't construct a $BUILDING|Y$ in $STATE|Y$", weSay = "Can't have a $BUILDING|Y$ built in it" })))))
      -- The same of a country or state that conditions are asked of and
      -- effects done to. Without its name the line is the game's own, opened
      -- with a capital.
    , ("is_ai", readAs ReadYesNo $ Polar
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_IS_AI" []
                "$COUNTRY|H$ is AI controlled." "Is AI controlled"))
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_IS_NOT_AI" []
                "$COUNTRY|H$ is not AI controlled." "Is not AI controlled")))
    , ("is_demilitarized_zone", readAs ReadYesNo $ Polar
            (Just (standsIn SlotScopeState "STATE" "TRIGGER_IS_DEMILITARIZED" []
                "$STATE|H$ is demilitarized." "Is demilitarized"))
            (Just (standsIn SlotScopeState "STATE" "TRIGGER_IS_NOT_DEMILITARIZED" []
                "$STATE|H$ is not demilitarized." "Is not demilitarized")))
    , ("is_border_conflict", readAs ReadYesNo $ Polar
            (Just (standsIn SlotScopeState "STATE" "TRIGGER_IS_BORDER_CONFLICT" []
                "$STATE|H$ is in border conflict." "Is in border conflict"))
            (Just (standsIn SlotScopeState "STATE" "TRIGGER_IS_NOT_BORDER_CONFLICT" []
                "$STATE|H$ is not in border conflict." "Is not in border conflict")))
    , ("has_border_war_with", readAs ReadCountry $ Polar
            (Just (standsIn SlotScopeCountry "NAME1" "TRIGGER_HAS_BORDER_WAR_WITH" [("NAME2", SlotCountry)]
                "$NAME1|H$ has a border war with $NAME2|H$" "Has a border war with $NAME2|H$"))
            (Just (standsIn SlotScopeCountry "NAME1" "TRIGGER_HAS_NOT_BORDER_WAR_WITH" [("NAME2", SlotCountry)]
                "$NAME1|H$ does not have a border war with $NAME2|H$" "Does not have a border war with $NAME2|H$")))
    , ("has_annex_war_goal", readAs ReadCountry $ Polar
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_HAVE_ANNEX_WAR_GOAL" [("ENEMY", SlotCountry)]
                "$COUNTRY|Y$ has annex war goal against $ENEMY|Y$." "Has annex war goal against $ENEMY|Y$"))
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_NOT_HAVE_ANNEX_WAR_GOAL" [("ENEMY", SlotCountry)]
                "$COUNTRY|Y$ does not have annex war goal against $ENEMY|Y$." "Does not have annex war goal against $ENEMY|Y$")))
      -- A faction template and a cosmetic tag are named as script names them:
      -- the game shows the name the faction or the country then goes by.
    , ("has_faction_template", readAs ReadScriptName $ Polar
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_HAS_FACTION_TEMPLATE" [("FACTION", SlotName)]
                "$COUNTRY|H$ is in $FACTION|H$ faction" "Is in $FACTION|H$ faction"))
            (Just (standsIn SlotScopeCountry "COUNTRY" "TRIGGER_HAS_NOT_FACTION_TEMPLATE" [("FACTION", SlotName)]
                "$COUNTRY|H$ is not in $FACTION|H$ faction" "Is not in $FACTION|H$ faction")))
    , ("set_cosmetic_tag", readAs ReadScriptName $ Plain
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_SET_COSMETIC_TAG" [("COSMETIC_NAME", SlotName)]
                "$COUNTRY|UH$ will be known as $COSMETIC_NAME|H$" "Will be known as $COSMETIC_NAME|H$"))
    , ("set_major", readAs ReadYesNo $ Toggle
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_SET_MAJOR_YES" []
                "$COUNTRY|U$ will receive default major status in the world." "Will receive default major status in the world")
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_SET_MAJOR_NO" []
                "$COUNTRY|U$ will lose default major status in the world." "Will lose default major status in the world"))
    , ("end_puppet", readAs ReadCountry $ Plain
            (standsIn SlotScopeCountry "NAME" "EFFECT_END_PUPPET" country
                "$NAME|UY$ removes puppet from $COUNTRY|Y$." "Removes puppet from $COUNTRY|Y$"))
    , ("remove_ideas_with_trait", readAs ReadName $ Plain
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_REMOVE_IDEAS_WITH_TRAIT" [("TRAIT", SlotName)]
                "Remove all $TRAIT$ ideas from $COUNTRY$." "Remove all $TRAIT$ ideas"))
      -- A contested state and a country contesting it, which the game names
      -- in brackets the engine fills. The statement stands in one of the two
      -- and names the other.
    , ("add_contested_owner", entry $ Plain (contested "EFFECT_ADD_CONTESTED_OWNER"
            "[State.GetName] becomes a contested state of [Country.GetNameWithFlag]"
            "$STATE$ becomes a contested state of $COUNTRY$" "Becomes a contested state of $COUNTRY$" "$STATE$ becomes a contested state"))
    , ("remove_contested_owner", entry $ Plain (contested "EFFECT_REMOVE_CONTESTED_OWNER"
            "[State.GetName] is no longer a contested state of [Country.GetNameWithFlag]"
            "$STATE$ is no longer a contested state of $COUNTRY$" "Is no longer a contested state of $COUNTRY$" "$STATE$ is no longer a contested state"))
    , ("has_contested_owner", entry $ Polar
            (Just (contested "TRIGGER_IS_CONTESTED_OWNER"
                "[Country.GetNameWithFlag] is contested owner of [State.GetName]"
                "$COUNTRY$ is contested owner of $STATE$" "$COUNTRY$ is contested owner" "Is contested owner of $STATE$"))
            (Just (contested "TRIGGER_IS_NOT_CONTESTED_OWNER"
                "[Country.GetNameWithFlag] is not contested owner of [State.GetName]"
                "$COUNTRY$ is not contested owner of $STATE$" "$COUNTRY$ is not contested owner" "Is not contested owner of $STATE$")))
      -- A relation modifier, one of the static modifiers, which holds between
      -- two countries. The game puts what it grants after the line, where here
      -- that is written under it.
    , ("add_relation_modifier", entry $ Plain (Fixed (override "EFFECT_ADD_RELATION_MODIFIER" relation Corrected
            { gameSays = "Gains $NAME|H$ when dealing with $TARGET|H$ - ($DESC$)"
            , weSay = "Gains $NAME|H$ when dealing with $TARGET|H$" })))
    , ("remove_relation_modifier", entry $ Plain (Fixed (override "EFFECT_REMOVE_RELATION_MODIFIER" relation Corrected
            { gameSays = "Removes $NAME|H$ when dealing with $TARGET|H$ - $DESC$"
            , weSay = "Removes $NAME|H$ when dealing with $TARGET|H$" })))
    , ("has_relation_modifier", entry $ polar
            (sentence "TRIGGER_HAS_RELATION_MODIFIER" [("MODIFIER", SlotName), ("COUNTRY", SlotCountry)])
            (sentence "TRIGGER_HAS_NOT_RELATION_MODIFIER" [("MODIFIER", SlotName), ("COUNTRY", SlotCountry)]))
      -- A sharing group's name is looked up by a handler in "HOI4.Common",
      -- under its key with @_name@ after it.
    , ("add_to_tech_sharing_group", entry $ Plain
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_ADD_COUNTRY_TO_TECH_SHARING_GROUP" [("GROUPNAME", SlotName)]
                "@$TAG$$COUNTRY|H$ joins $GROUPNAME|Y$ research sharing group." "Joins $GROUPNAME|Y$ research sharing group"))
    , ("remove_from_tech_sharing_group", entry $ Plain
            (standsIn SlotScopeCountry "COUNTRY" "EFFECT_REMOVE_COUNTRY_FROM_TECH_SHARING_GROUP" [("GROUPNAME", SlotName)]
                "@$TAG$$COUNTRY|H$ leaves $GROUPNAME|Y$ research sharing group." "Leaves $GROUPNAME|Y$ research sharing group"))
    , ("add_project_progress_ratio", readAs ReadNumber $ Plain (ByKnown SlotScopeProject
            (Fixed (sentence "EFFECT_ADD_SPECIAL_PROJECT_PROGRESS" [("PROGRESS", SlotNumber), ("PROJECT", SlotScopeProject)]))
            (Fixed (override "EFFECT_ADD_SPECIAL_PROJECT_PROGRESS" [("PROGRESS", SlotNumber)] Corrected
                { gameSays = "Add $PROGRESS|%H$ progress to special project $PROJECT|H$"
                , weSay = "Add $PROGRESS|%H$ progress to the special project" }))))
      -- A raid sets back whatever project the state it strikes is working on,
      -- by a number of days only the game can reckon.
    , ("raid_reduce_project_progress_ratio", readAs ReadNumber $ Plain (Fixed
            (override "EFFECT_REDUCE_SPECIAL_PROJECT_PROGRESS" [("PROGRESS", SlotNumber)] Corrected
                { gameSays = "$PROJECT|H$ loses $PROGRESS|%R$ progress, setting the project back by an estimated $DAYS|R$ days."
                , weSay = "The special project there loses $PROGRESS|%R$ progress" })))
      -- The game names the scientist in these, who is whoever the statement
      -- stands in and is named by the line above it.
    , ("remove_scientist_role", readAs ReadAlways $ Plain (Fixed
            (override "EFFECT_REMOVE_SCIENTIST_ROLE" [] Corrected
                { gameSays = "$CHARACTER|H$ stops being a scientist", weSay = "stops being a scientist" })))
    , ("is_scientist_injured", readAs ReadYesNo $ polar
            (override "SCIENTIST_IS_INJURED" [] Corrected { gameSays = "$NAME|Y$ is injured", weSay = "Is injured" })
            (override "SCIENTIST_IS_NOT_INJURED" [] Corrected { gameSays = "$NAME|Y$ is healthy", weSay = "Is healthy" }))
    , ("is_active_scientist", readAs ReadYesNo $ polar
            (override "SCIENTIST_IS_ASSIGNED_TO_A_PROJECT" [] Corrected
                { gameSays = "Scientist $NAME|Y$ is assigned to a project", weSay = "Is assigned to a project" })
            (override "SCIENTIST_IS_NOT_ASSIGNED_TO_A_PROJECT" [] Corrected
                { gameSays = "Scientist $NAME|Y$ is not assigned to a project", weSay = "Is not assigned to a project" }))
    , ("injure_scientist_for_days", readAs ReadNumber $ Plain (Fixed
            (override "SPECIAL_PROJECT_INJURE_SCIENTIST_FOR_DAYS" [("DAYS", SlotNumber)] Corrected
                { gameSays = "[Character.GetName] will be injured for $DAYS|Y$ day(s)"
                , weSay = "Will be injured for $DAYS|Y$ day(s)" })))
      -- A border war is named by the two states it is fought between.
    , ("has_border_war_between", readAs (ReadBlock Nothing borderWar) $ polar
            (sentence "TRIGGER_HAS_BORDER_WAR" (sides "attacker" "defender"))
            (sentence "TRIGGER_HAS_NOT_BORDER_WAR" (sides "attacker" "defender")))
    , ("cancel_border_war", readAs (ReadBlock Nothing (Field "dont_fire_events" FieldUnsaid : borderWar)) $
            effect "EFFECT_CANCEL_BORDER_WAR" (sides "attacker" "defender"))
      -- Ended with neither side named the winner, the war is called off.
    , ("finalize_border_war", readAs (ReadBlock Nothing (Field "attacker_win" FieldFlag : Field "defender_win" FieldFlag : borderWar)) $
            Plain (ByKnown (SlotField "attacker_win")
                (Fixed (sentence "EFFECT_FINALIZE_BORDER_WAR" (sides "attacker" "defender")))
                (ByKnown (SlotField "defender_win")
                    (Fixed (sentence "EFFECT_FINALIZE_BORDER_WAR" (sides "defender" "attacker")))
                    (Fixed (sentence "EFFECT_CANCEL_BORDER_WAR" (sides "attacker" "defender"))))))
      -- A subject's own wars end as it is made one unless script says not,
      -- which the game's line says nothing of either way.
    , ("puppet", readAs (ReadBlock (Just "target")
                [Field "target" FieldCountry, Field "end_wars" FieldFlagOn, Field "end_civil_wars" FieldFlagOn, Field "always" FieldUnsaid]) $
            Plain (ByKnown (SlotField "end_wars")
                (ByKnown (SlotField "end_civil_wars")
                    (puppet ", ending its wars and civil wars")
                    (puppet ", ending its wars"))
                (ByKnown (SlotField "end_civil_wars")
                    (puppet ", ending its civil wars")
                    (puppet ""))))
      -- The game's line gives the date a truce runs to, which script does not.
      -- A truce of no days ends the one there is.
    , ("set_truce", readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "days" FieldDays]) $
            Plain (ByKnown (SlotField "days")
                (ByNumber (SlotField "days") [(0, ours "End the truce with $COUNTRY$" [("COUNTRY", SlotField "target")])]
                    (ours "Truce with $COUNTRY$ for '''$DAYS$'''" [("COUNTRY", SlotField "target"), ("DAYS", SlotField "days")]))
                (Fixed (ours "Truce with $COUNTRY$" [("COUNTRY", SlotField "target")]))))
    , ("set_nationality", readAs (ReadBlock (Just "target_country") [Field "target_country" FieldCountry, Field "character" FieldName]) $
            Plain (ByKnown (SlotField "character")
                (Fixed (ours "Set nationality of ''“$NAME$”'' to $COUNTRY$" [("NAME", SlotField "character"), ("COUNTRY", SlotField "target_country")]))
                (Fixed (sentence "EFFECT_SET_LEADER_NATIONALITY" [("COUNTRYDEF", SlotField "target_country")]))))
    , ("transfer_ship", readAs (ReadBlock Nothing
                [Field "type" FieldName, Field "target" FieldCountry, Field "prefer_name" FieldText, Field "exclude_refitting" FieldUnsaid]) $
            Plain (ByKnown (SlotField "prefer_name")
                (Fixed (ours "Transfer a $NAME$, by preference ''$SHIP$'', to $COUNTRY$"
                    [("NAME", SlotField "type"), ("SHIP", SlotField "prefer_name"), ("COUNTRY", SlotField "target")]))
                (Fixed (ours "Transfer a $NAME$, to $COUNTRY$" [("NAME", SlotField "type"), ("COUNTRY", SlotField "target")]))))
      -- The winner is saved under a name the game gives it where script gives
      -- none.
    , ("get_highest_scored_country", readAs (ReadBlock Nothing [Field "scorer" FieldScriptName, Field "var" FieldScriptName]) $
            Plain (ByKnown (SlotField "var")
                (Fixed (ours "Save the country that scores highest by $SCORER$ in the variable $VAR$" [("SCORER", SlotField "scorer"), ("VAR", SlotField "var")]))
                (Fixed (ours "Save the country that scores highest by $SCORER$ in the variable <tt>highest_scored_country</tt>" [("SCORER", SlotField "scorer")]))))
    , ("add_mines", readAs (ReadBlock Nothing [Field "region" FieldRegion, Field "amount" FieldNumber]) $ Plain (BySign (SlotField "amount")
            (sentence "ADD_MINES_EFFECT" [("NUM", SlotField "amount"), ("REGION", SlotField "region")])
            (sentence "REMOVE_MINES_EFFECT" [("NUM", SlotField "amount"), ("REGION", SlotField "region")])))
    , ("set_capital", readAs (ReadBlock (Just "state") [Field "state" FieldState, Field "remember_old_capital" FieldUnsaid]) $
            effect "EFFECT_SET_CAPITAL" [("STATE", SlotField "state")])
    , ("create_faction_from_template", readAs (ReadBlock (Just "template")
                [Field "template" FieldScriptName, Field "name" FieldName, Field "icon" FieldUnsaid, Field "color" FieldUnsaid]) $
            -- The game writes create_faction's line for it, which names the
            -- faction; one named after its template has a name only the
            -- template knows. The game's line leaves the template out, and
            -- it goes under the line.
            Listed (ByKnown (SlotField "name")
                    (Fixed (sentence "EFFECT_CREATE_FACTION" [("NAME", SlotField "name")]))
                    (Fixed (ours "Create the faction from the template $TEMPLATE$" [("TEMPLATE", SlotField "template")])))
                [ (SlotField "template", ByKnown (SlotField "name")
                    (Fixed (ours "From the template $TEMPLATE$" [("TEMPLATE", SlotField "template")]))
                    (Fixed (ours "" []))) ])
      -- Things counted. The game has words for "at least" and "at most" of
      -- most of them and for nothing else.
    , ("has_navy_size", readAs (ReadBlock Nothing
                [sized, Field "type" FieldName, Field "unit" (FieldAs "type" FieldName), Field "archetype" (FieldAs "type" FieldName)]) $
            leastMost
                (ofType (sentence "TRIGGER_HAS_NAVY_SIZE_OF_TYPE_AT_LEAST" [sizeOf, kind]) (sentence "TRIGGER_HAS_NAVY_SIZE_AT_LEAST" [sizeOf]))
                (ofType (sentence "TRIGGER_HAS_NAVY_SIZE_OF_TYPE_AT_MOST" [sizeOf, kind]) (sentence "TRIGGER_HAS_NAVY_SIZE_AT_MOST" [sizeOf])))
      -- An army's size is its strength in divisions at full strength, which
      -- could in theory fall between two whole numbers and has never been
      -- compared with anything but a whole number in practice. It is worded as
      -- a count all the same.
    , ("has_army_size", readAs (ReadBlock Nothing [sized, Field "type" FieldName]) $
            leastMost
                (ofType (sentence "TRIGGER_HAS_ARMY_SIZE_OF_TYPE_AT_LEAST" [sizeOf, kind]) (sentence "TRIGGER_HAS_ARMY_SIZE_AT_LEAST" [sizeOf]))
                (ofType (sentence "TRIGGER_HAS_ARMY_SIZE_OF_TYPE_AT_MOST" [sizeOf, kind]) (sentence "TRIGGER_HAS_ARMY_SIZE_AT_MOST" [sizeOf])))
    , ("has_deployed_air_force_size", readAs (ReadBlock Nothing [sized, Field "type" FieldName]) $
            leastMost
                (ofType (sentence "TRIGGER_HAS_DEPLOYED_AIR_FORCE_SIZE_OF_TYPE_AT_LEAST" [sizeOf, kind]) (sentence "TRIGGER_HAS_DEPLOYED_AIR_FORCE_SIZE_AT_LEAST" [sizeOf]))
                (ofType (sentence "TRIGGER_HAS_DEPLOYED_AIR_FORCE_SIZE_OF_TYPE_AT_MOST" [sizeOf, kind]) (sentence "TRIGGER_HAS_DEPLOYED_AIR_FORCE_SIZE_AT_MOST" [sizeOf])))
    , ("has_army_manpower", readAs (ReadBlock Nothing [sized, Field "type" FieldName]) $
            leastMostOr
                (ofType (manpower (sentence "TRIGGER_HAS_ARMY_MANPOWER_OF_TYPE_AT_LEAST" [sizeOf, kind]))
                        (manpower (sentence "TRIGGER_HAS_ARMY_MANPOWER_AT_LEAST" [sizeOf])))
                (ofType (manpower (sentence "TRIGGER_HAS_ARMY_MANPOWER_OF_TYPE_AT_MOST" [sizeOf, kind]))
                        (manpower (sentence "TRIGGER_HAS_ARMY_MANPOWER_AT_MOST" [sizeOf])))
                (ofType (manpower (ours "Exactly $AMOUNT|*2H$ manpower in $TYPE|H$ divisions" [sizeOf, kind]))
                        (manpower (ours "Exactly $AMOUNT|*2H$ manpower in divisions in the field" [sizeOf]))))
    , ("divisions_in_state", readAs (ReadBlock Nothing
                [sized, Field "state" FieldState, Field "type" FieldName, Field "unit" (FieldAs "type" FieldName)]) $
            leastMostOr
                (ofType (sentence "TRIGGER_AT_LEAST_DIVISIONS_OF_TYPE_IN_STATE" [sizeOf, kind, inState]) (sentence "TRIGGER_AT_LEAST_DIVISIONS_IN_STATE" [sizeOf, inState]))
                (ofType (sentence "TRIGGER_AT_MOST_DIVISIONS_OF_TYPE_IN_STATE" [sizeOf, kind, inState]) (sentence "TRIGGER_AT_MOST_DIVISIONS_IN_STATE" [sizeOf, inState]))
                (ofType
                    (ours "Exactly $AMOUNT|H$ $TYPE|H$ divisions in $STATE|H$" [sizeOf, kind, inState])
                    (ours "Exactly $AMOUNT|H$ divisions in $STATE|H$" [sizeOf, inState])))
    , ("divisions_in_border_state", readAs (ReadBlock Nothing
                [sized, Field "state" FieldState, Field "border_state" FieldState, Field "type" FieldName, Field "unit" (FieldAs "type" FieldName)]) $
            leastMost
                (ofType (sentence "TRIGGER_AT_LEAST_DIVISIONS_OF_TYPE_IN_STATE_AGAINST" [sizeOf, kind, inState, against])
                        (sentence "TRIGGER_AT_LEAST_DIVISIONS_IN_STATE_AGAINST" [sizeOf, inState, against]))
                (ofType (sentence "TRIGGER_AT_MOST_DIVISIONS_OF_TYPE_IN_STATE_AGAINST" [sizeOf, kind, inState, against])
                        (sentence "TRIGGER_AT_MOST_DIVISIONS_IN_STATE_AGAINST" [sizeOf, inState, against])))
      -- The manpower of the divisions in a state, which the game puts
      -- together from its words for the comparison, the number, and one of
      -- two keys for what the number is of.
    , ("army_manpower_in_state", readAs (ReadBlock Nothing
                [Field "amount" FieldCompared, Field "state" FieldState, Field "type" FieldName, Field "unit" (FieldAs "type" FieldName)]) $
            comparedIn $ \(word, _) -> ofType
                (deployed word (sentence "TRIGGER_ARMY_MANPOWER_IN_STATE_OF_TYPE" [inState, kind]))
                (deployed word (sentence "TRIGGER_ARMY_MANPOWER_IN_STATE" [inState])))
    , ("ships_in_area", readAs (ReadBlock Nothing [sized, Field "area" FieldRegion, Field "type" FieldName]) $
            leastMost
                (ofType (sentence "TRIGGER_AT_LEAST_SHIPS_OF_TYPE_IN_AREA" [sizeOf, kind, ("AREA", SlotField "area")]) (sentence "TRIGGER_AT_LEAST_SHIPS_IN_AREA" [sizeOf, ("AREA", SlotField "area")]))
                (ofType (sentence "TRIGGER_AT_MOST_SHIPS_OF_TYPE_IN_AREA" [sizeOf, kind, ("AREA", SlotField "area")]) (sentence "TRIGGER_AT_MOST_SHIPS_IN_AREA" [sizeOf, ("AREA", SlotField "area")])))
      -- Of ships in a state's ports the game has words for every comparison.
    , ("ships_in_state_ports", readAs (ReadBlock Nothing [sized, Field "state" FieldState, Field "type" FieldName]) $
            Counted (SlotField "size")
                (Just (inPorts "MORE_THAN")) (Just (inPorts "LESS_THAN")) (Just (inPorts "AT_LEAST")) (Just (inPorts "AT_MOST")) Nothing)
      -- "Has 5 volunteers or more" is the game's "at least".
    , ("has_volunteers_amount_from", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "count" FieldCompared]) $
            Counted (SlotField "count") Nothing
                (Just (Fixed (sentence "TRIGGER_HAS_VOLUNTEERS_LESS_THAN" [("VALUE", SlotField "count"), ("COUNTRY2", SlotField "tag")])))
                (Just (Fixed (sentence "TRIGGER_HAS_VOLUNTEERS_MORE_THAN" [("VALUE", SlotField "count"), ("COUNTRY2", SlotField "tag")])))
                Nothing Nothing)
    , ("num_faction_members", readAs (ReadComparison "more than" "fewer than" MsgNumFactionMembersVar) $
            Counted SlotNumber Nothing
                (Just (Fixed (sentence "TRIGGER_FACTION_HAS_LESS_MEMBERS" [("AMOUNT", SlotNumber)])))
                (Just (Fixed (sentence "TRIGGER_FACTION_HAS_AT_LEAST_MEMBERS" [("AMOUNT", SlotNumber)])))
                Nothing Nothing)
      -- Things measured, not counted, of which more than a number and at
      -- least that number are the same thing said.
    , ("distance_to", readAs (ReadBlock Nothing [Field "target" FieldState, Field "value" FieldCompared]) $
            measured (SlotField "value")
                (sentence "TRIGGER_DISTANCE_AT_LEAST" [("VALUE", SlotField "value"), ("STATE", SlotField "target")])
                (sentence "TRIGGER_DISTANCE_AT_MOST" [("VALUE", SlotField "value"), ("STATE", SlotField "target")]))
    , ("any_war_score", readAs (ReadComparison "over" "under" MsgAnyWarScoreVar) $
            measured SlotNumber
                (sentence "TRIGGER_HAS_ANY_WAR_SCORE_AT_LEAST" [("VALUE", SlotNumber)])
                (sentence "TRIGGER_HAS_ANY_WAR_SCORE_AT_MOST" [("VALUE", SlotNumber)]))
      -- Effects with more to say than one line holds.
    , ("start_border_war", readAs (ReadBlock Nothing
                ([Field "attacker" (FieldBlock side), Field "defender" (FieldBlock side), Field "change_state_after_war" FieldFlag]
                 ++ map unsaid ["combat_width", "minimum_duration_in_days", "dig_in_factor", "terrain_factor"])) $
            Listed (ByKnown (SlotField "change_state_after_war")
                    (Fixed (ours "Starts a border war between $STATE1|H$ and $STATE2|H$, transferring ownership of the state to the winner"
                        (sides "attacker.state" "defender.state")))
                    (Fixed (sentence "EFFECT_START_BORDER_WAR" (sides "attacker.state" "defender.state"))))
                [ fires "attacker.on_win" "For the attacker trigger $EVENT$ on win"
                , fires "defender.on_win" "For the defender trigger $EVENT$ on win"
                , fires "attacker.on_lose" "For the attacker trigger $EVENT$ on loss"
                , fires "defender.on_lose" "For the defender trigger $EVENT$ on loss"
                , fires "attacker.on_cancel" "For the attacker trigger $EVENT$ on cancel"
                , fires "defender.on_cancel" "For the defender trigger $EVENT$ on cancel" ])
      -- The game's line for a side's modifier does not say whose it is.
    , ("set_border_war_data", readAs (ReadBlock Nothing
                (borderWar ++
                    [ Field "combat_width" FieldNumber, Field "attacker_modifier" FieldNumber, Field "defender_modifier" FieldNumber
                    , Field "change_state_after_war" FieldYesNo, unsaid "dont_fire_events" ])) $
            Listed (Fixed (sentence "EFFECT_UPDATE_BORDER_WAR" (sides "attacker" "defender")))
                [ (SlotField "combat_width", Fixed (sentence "EFFECT_UPDATE_BORDER_WAR_COMBAT_WIDTH" [("NUM", SlotField "combat_width")]))
                , (SlotField "attacker_modifier", Fixed (ours "Attacker combat modifier: $NUM|+=%0$" [("NUM", SlotField "attacker_modifier")]))
                , (SlotField "defender_modifier", Fixed (ours "Defender combat modifier: $NUM|+=%0$" [("NUM", SlotField "defender_modifier")]))
                , (SlotField "change_state_after_war", Fixed (sentence "EFFECT_UPDATE_BORDER_WAR_CHANGE_STATE" [("VAL", SlotField "change_state_after_war")])) ])
      -- The game's line for a balance of power set to a value names the side
      -- the value leans to, which script does not.
    , ("set_power_balance", readAs (ReadBlock Nothing
                [ Field "id" FieldName, Field "set_value" FieldNumber, Field "left_side" FieldName, Field "right_side" FieldName
                , Field "set_default" FieldFlag ]) $
            Listed (Fixed (ours "The '''$NAME$''' becomes active" [("NAME", SlotField "id")]))
                [ (SlotField "set_value", Fixed (ours "Set to '''$VAL|%0$'''" [("VAL", SlotField "set_value")]))
                , (SlotField "left_side", Fixed (ours "Left side: '''$NAME$'''" [("NAME", SlotField "left_side")]))
                , (SlotField "right_side", Fixed (ours "Right side: '''$NAME$'''" [("NAME", SlotField "right_side")]))
                , (SlotField "set_default", Fixed (ours "Set back to its starting value" [])) ])
      -- Ratios, of which the game says "or more" and "or less".
    , ("strength_ratio", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "ratio" FieldCompared]) $
            Counted (SlotField "ratio")
                (Just (Fixed (comparedTo "TRIGGER_STRENGTH_RATIO_MORE_THAN"))) (Just (Fixed (comparedTo "TRIGGER_STRENGTH_RATIO_LESS_THAN")))
                (Just (Fixed (comparedTo "TRIGGER_STRENGTH_RATIO_MORE_THAN"))) (Just (Fixed (comparedTo "TRIGGER_STRENGTH_RATIO_LESS_THAN")))
                (Just (Fixed (ours "Estimated army strength ratio of exactly $VALUE|H0%$ compared to $COUNTRY2$"
                    [("VALUE", SlotField "ratio"), ("COUNTRY2", SlotField "tag")]))))
    , ("fighting_army_strength_ratio", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "ratio" FieldCompared]) $
            measured (SlotField "ratio")
                (comparedTo "TRIGGER_FIGHTING_ARMY_STRENGTH_RATIO_MORE_THAN") (comparedTo "TRIGGER_FIGHTING_ARMY_STRENGTH_RATIO_LESS_THAN"))
    , ("naval_strength_ratio", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "ratio" FieldCompared]) $
            measured (SlotField "ratio")
                (comparedTo "TRIGGER_NAVAL_STRENGTH_RATIO_MORE_THAN") (comparedTo "TRIGGER_NAVAL_STRENGTH_RATIO_LESS_THAN"))
    , ("alliance_strength_ratio", readAs ReadCompared $ measured SlotNumber
            (sentence "TRIGGER_ALLIANCE_STRENGTH_RATIO_MORE_THAN" value) (sentence "TRIGGER_ALLIANCE_STRENGTH_RATIO_LESS_THAN" value))
    , ("enemies_strength_ratio", readAs ReadCompared $ measured SlotNumber
            (sentence "TRIGGER_ENEMIES_STRENGTH_RATIO_MORE_THAN" value) (sentence "TRIGGER_ENEMIES_STRENGTH_RATIO_LESS_THAN" value))
    , ("alliance_naval_strength_ratio", readAs ReadCompared $ measured SlotNumber
            (sentence "TRIGGER_ALLIANCE_NAVAL_STRENGTH_RATIO_MORE_THAN" value) (sentence "TRIGGER_ALLIANCE_NAVAL_STRENGTH_RATIO_LESS_THAN" value))
    , ("enemies_naval_strength_ratio", readAs ReadCompared $ measured SlotNumber
            (sentence "TRIGGER_ENEMIES_NAVAL_STRENGTH_RATIO_MORE_THAN" value) (sentence "TRIGGER_ENEMIES_NAVAL_STRENGTH_RATIO_LESS_THAN" value))
      -- Shares, of which the game says "more than" and "less than" and has no
      -- words for either denied; ours follow its own.
    , ("ic_ratio", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "ratio" FieldCompared]) $
            share [("VALUE", SlotField "ratio"), ("COUNTRY", SlotField "tag")]
                ("TRIGGER_IC_RATIO_MORE_THAN", "Has more than $VALUE|%0Y$ of $COUNTRY$'s total number of factories."
                    , "Has at most $VALUE|%0Y$ of $COUNTRY$'s total number of factories.")
                ("TRIGGER_IC_RATIO_LESS_THAN", "Has less than $VALUE|%0Y$ of $COUNTRY$'s total number of factories."
                    , "Has at least $VALUE|%0Y$ of $COUNTRY$'s total number of factories."))
    , ("stockpile_ratio", readAs (ReadBlock Nothing [Field "archetype" FieldName, Field "ratio" FieldCompared]) $
            share [("VALUE", SlotField "ratio"), ("EQUIPMENT", SlotField "archetype")]
                ("TRIGGER_STOCKPILE_MORE_THAN", "Has more than $VALUE|%0Y$ of fielded $EQUIPMENT$ in stockpile."
                    , "Has at most $VALUE|%0Y$ of fielded $EQUIPMENT$ in stockpile.")
                ("TRIGGER_STOCKPILE_RATIO_LESS_THAN", "Has less than $VALUE|%0Y$ of fielded $EQUIPMENT$ in stockpile."
                    , "Has at least $VALUE|%0Y$ of fielded $EQUIPMENT$ in stockpile."))
      -- Simple statements the game has words for.
      -- A province with no name of its own is written "province (123)", which
      -- the game's "province" after it would say twice.
    , ("controls_province", entry $ polar
            (override "TRIGGER_CONTROLS_PROVINCE" [("PROVINCE", SlotName)] Corrected
                { gameSays = "Controls $PROVINCE|H$ province", weSay = "Controls $PROVINCE|H$" })
            (override "TRIGGER_NOT_CONTROLS_PROVINCE" [("PROVINCE", SlotName)] Corrected
                { gameSays = "Does not control $PROVINCE|H$ province", weSay = "Does not control $PROVINCE|H$" }))
    , ("reset_province_name", entry $ effect "EFFECT_RESET_PROVINCE_NAME" named)
    , ("has_decision", entry $ namedBy "DECISION" "TRIGGER_HAS_DECISION" "TRIGGER_HAS_NOT_DECISION")
    , ("add_threat", readAs ReadNumber $ Plain (BySign SlotNumber
            (tension (sentence "EFFECT_ADD_THREAT" [("THREAT", SlotNumber)]))
            (tension (sentence "EFFECT_REMOVE_THREAT" [("THREAT", SlotNumber)]))))
    , ("add_extra_state_shared_building_slots",
            readAs (ReadNumberOrVar (MsgAddExtraStateSharedBuildingSlotsVar "{{icon|building slot|1}}")) $ Plain (BySign SlotNumber
                (slots (sentence "EFFECT_ADD_EXTRA_STATE_SHARED_BUILDING_SLOTS" [("COUNT", SlotNumber)]))
                (slots (sentence "EFFECT_REMOVE_EXTRA_STATE_SHARED_BUILDING_SLOTS" [("COUNT", SlotNumber)]))))
    , ("set_unit_organization", readAs ReadNumber $ effect "EFFECT_SET_UNIT_ORGANIZATION" [("VAL", SlotNumber)])
    , ("gain_xp", readAs ReadNumber $ effect "EFFECT_GAIN_XP" [("VALUE", SlotNumber)])
    , ("modify_tech_sharing_bonus", readAs (ReadBlock Nothing [Field "id" FieldName, Field "bonus" FieldNumber]) $
            effect "EFFECT_MODIFY_COUNTRY_TECH_SHARING_BONUS" [("BONUS", SlotField "bonus"), ("GROUPNAME", SlotField "id")])
    , ("difficulty", readAs ReadCompared $ share [("DIFFICULTY", SlotNumber)]
            ("TRIGGER_DIFFICULTY_HIGHER", "Difficulty is higher than $DIFFICULTY|H$", "Difficulty is at most $DIFFICULTY|H$")
            ("TRIGGER_DIFFICULTY_LOWER", "Difficulty is lower than $DIFFICULTY|H$", "Difficulty is at least $DIFFICULTY|H$"))
      -- The game has no words for a war no longer than a number of months.
    , ("war_length_with", readAs (ReadBlock Nothing [Field "tag" FieldCountry, Field "months" FieldCompared]) $
            Counted (SlotField "months")
                (Just (Fixed (sentence "TRIGGER_HAS_WAR_LENGTH_WITH_MORE_THAN" atWarFor)))
                (Just (Fixed (sentence "TRIGGER_HAS_WAR_LENGTH_WITH_LESS_THAN" atWarFor)))
                (Just (Fixed (sentence "TRIGGER_HAS_WAR_LENGTH_WITH_MORE_THAN" atWarFor)))
                (Just (Fixed (override "TRIGGER_HAS_WAR_LENGTH_WITH_LESS_THAN" atWarFor Corrected
                    { gameSays = "Has been at war with $COUNTRY2|H$ shorter than $VALUE|H$ months"
                    , weSay = "Has been at war with $COUNTRY2|H$ for at most $VALUE|H$ months" })))
                Nothing)
      -- The game's words for these name a faction or a leader the statement
      -- does not: whichever the country it stands in is in, or is.
    , ("dismantle_faction", entry $ Plain (Fixed (override "EFFECT_DISMANTLE_FACTION" [] Corrected
            { gameSays = "Remove $NAME|Y$ Faction.", weSay = "Disband the faction" })))
    , ("set_faction_leader", readAs ReadAlways $ Plain (Fixed (override "EFFECT_SET_FACTION_LEADER" [] Corrected
            { gameSays = "Set as leader of $NAME|Y$ Faction.", weSay = "Set as leader of the faction" })))
      -- The game writes remove_from_faction's line for it.
    , ("leave_faction", entry $ Plain (standsIn SlotScopeCountry "COUNTRY" "EFFECT_REMOVE_FROM_FACTION" []
            "$COUNTRY|UY$ leaves faction." "Leaves faction"))
    , ("retire", entry $ Plain (Fixed (override "EFFECT_RETIRE_COUNTRY_LEADER" [] Corrected
            { gameSays = "$NAME|Y$ retires.", weSay = "Retires" })))
    , ("retire_character", entry $ Plain (ByKnown SlotScopeCountry
            (Fixed (sentence "EFFECT_RETIRE_CHARACTER" [("NAME", SlotName), ("COUNTRY", SlotScopeCountry)]))
            (Fixed (override "EFFECT_RETIRE_CHARACTER" named Corrected
                { gameSays = "Retire $NAME|H$ from $COUNTRY|Y$", weSay = "Retire $NAME|H$" }))))
      -- Simple statements the game has no words for, or none that say as much.
    , ("teleport_railway_guns_to_deploy_province", entry $ Plain (Fixed
            (ours "Teleport the railway guns to the province they are deployed to" [])))
    , ("is_on_same_continent_as", readAs ReadState $ polar
            (ours "Is on the same continent as $STATE$" [("STATE", SlotState)])
            (ours "Is ''not'' on the same continent as $STATE$" [("STATE", SlotState)]))
    , ("add_faction_influence_ratio", readAs (ReadNumberOrVar MsgAddFactionInfluenceRatioVar) $ Plain (Fixed
            (ours "Add $VAL|+=%0$ '''Faction Influence''' for our country in our faction" [("VAL", SlotNumber)])))
    , ("faction_influence_ratio", readAs ReadCompared $ oursCompared value
            "Holds more than $VALUE|H%0$ of the faction's influence" "Holds less than $VALUE|H%0$ of the faction's influence"
            "Holds at least $VALUE|H%0$ of the faction's influence" "Holds at most $VALUE|H%0$ of the faction's influence")
      -- The game writes casualties' lines for it, which count casualties
      -- one by one where script counts thousands.
    , ("casualties_k", readAs ReadCompared $ Compare
            { wMore = Fixed (thousandCasualties "CASUALTIES_GREATER_THEN" "more than")
            , wLess = Fixed (thousandCasualties "CASUALTIES_LESS_THEN" "fewer than")
            , wAtLeast = Just (Fixed (thousandCasualties "CASUALTIES_LESS_THEN" "at least"))
            , wAtMost = Just (Fixed (thousandCasualties "CASUALTIES_GREATER_THEN" "at most")) })
    , ("num_of_civilian_factories_available_for_projects", readAs ReadCompared $ oursCompared value
            "Has more than $VALUE|H$ {{icon|Cic|1}} that can be used for projects" "Has less than $VALUE|H$ {{icon|Cic|1}} that can be used for projects"
            "Has at least $VALUE|H$ {{icon|Cic|1}} that can be used for projects" "Has at most $VALUE|H$ {{icon|Cic|1}} that can be used for projects")
    , ("has_scientist_level", readAs (ReadBlock Nothing [Field "specialization" FieldName, Field "level" FieldCompared]) $
            Counted (SlotField "level")
                (Just (Fixed (ofLevel "more than"))) (Just (Fixed (ofLevel "less than")))
                (Just (Fixed (ofLevel "at least"))) (Just (Fixed (ofLevel "at most"))) (Just (Fixed (ofLevel "exactly"))))
      -- More statements written as a block of fields.
    , ("add_to_war", readAs (ReadBlock Nothing
                [Field "targeted_alliance" FieldCountry, Field "enemy" FieldCountry, unsaid "hostility_reason", unsaid "single_target_only"]) $
            effect "EFFECT_ADD_TO_WAR" [("COUNTRY1", SlotField "targeted_alliance"), ("COUNTRY2", SlotField "enemy")])
      -- The game names whoever annexes, which the line above this one does
      -- wherever it is known; of the troops it says nothing.
    , ("annex_country", readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "transfer_troops" FieldYesNo]) $
            Plain (ByWord (SlotField "transfer_troops")
                [("yes", annexes " (troops transferred)"), ("no", annexes " (troops not transferred)")]
                (annexes "")))
    , ("add_named_threat", readAs (ReadBlock Nothing [Field "threat" FieldNumber, Field "name" FieldName]) $
            Plain (BySign (SlotField "threat")
                (tension (ours "World Tension is increased by $THREAT|1R$ (''$NAME$'')" [("THREAT", SlotField "threat"), ("NAME", SlotField "name")]))
                (tension (ours "World Tension is decreased by $THREAT|1G$ (''$NAME$'')" [("THREAT", SlotField "threat"), ("NAME", SlotField "name")]))))
    , ("give_resource_rights", readAs (ReadBlock Nothing
                [Field "receiver" FieldCountry, Field "state" FieldState, Field "resources" FieldNames]) $
            Plain (ByKnown (SlotField "resources")
                (Fixed (sentence "EFFECT_GIVE_SPECIFIC_RESOURCE_RIGHTS"
                    [("RECEIVER", SlotField "receiver"), ("RESOURCES", SlotField "resources"), ("STATE", SlotField "state")]))
                (Fixed (sentence "EFFECT_GIVE_RESOURCE_RIGHTS" [("RECEIVER", SlotField "receiver"), ("STATE", SlotField "state")]))))
    , ("set_division_template_cap", readAs (ReadBlock Nothing [Field "division_template" FieldText, Field "division_cap" FieldNumber]) $
            effect "EFFECT_SET_TEMPLATE_DIVISION_CAP" [("NAME", SlotField "division_template"), ("CAP", SlotField "division_cap")])
    , ("clear_division_template_cap", readAs (ReadBlock Nothing [Field "division_template" FieldText]) $
            effect "EFFECT_CLEAR_TEMPLATE_DIVISION_CAP" [("NAME", SlotField "division_template")])
    , ("remove_wargoal", readAs (ReadBlock Nothing [Field "type" FieldNameOrAll, Field "target" FieldCountry]) $
            Plain (ByKnown (SlotField "type")
                (Fixed (sentence "EFFECT_REMOVE_WARGOAL" [("NAME", SlotField "type"), ("COUNTRY", SlotField "target")]))
                (Fixed (ours "Remove all war goals on $COUNTRY|Y$" [("COUNTRY", SlotField "target")]))))
    , ("set_province_name", readAs (ReadBlock Nothing [Field "id" FieldProvince, Field "name" FieldName]) $
            -- A province with no name of its own is written "province (123)",
            -- which does not open a sentence well.
            Plain (Fixed (override "EFFECT_SET_PROVINCE_NAME" [("OLDNAME", SlotField "id"), ("NAME", SlotField "name")] Corrected
                { gameSays = "$OLDNAME|Y$ is renamed to $NAME|Y$.", weSay = "Rename $OLDNAME|Y$ to $NAME|Y$" })))
    , ("destroy_ships", readAs (ReadBlock Nothing [Field "type" FieldName, Field "count" FieldNumberOrAll]) $
            Plain (ByKnown (SlotField "count")
                -- The game colours the type and its plural "s" apart, which
                -- the wiki's bold would write as two runs of it end to end.
                (Fixed (override "EFFECT_DESTROY_SHIPS" [("COUNT", SlotField "count"), ("TYPE", SlotField "type")] Corrected
                    { gameSays = "Destroy $COUNT|H$ $TYPE|H$§Hs§!", weSay = "Destroy $COUNT|H$ §H$TYPE$s§!" }))
                -- For every ship of the type the game puts its word for all
                -- where the number goes.
                (Fixed ((override "EFFECT_DESTROY_SHIPS" [("TYPE", SlotField "type")] Corrected
                    { gameSays = "Destroy $COUNT|H$ $TYPE|H$§Hs§!", weSay = "Destroy $COUNT|H$ §H$TYPE$s§!" })
                    { sParts = [("COUNT", sentence "EFFECT_DESTROY_SHIPS_ALL" [])] }))))
      -- World tension a country has caused, which script gives in points
      -- where the game's format takes a share of one.
    , ("has_added_tension_amount", readAs ReadCompared $ Compare
            { wMore = Fixed (tension (sentence "TRIGGER_MORE_THAN_X_THREAT_ADDED" caused))
            , wLess = Fixed (tension (sentence "TRIGGER_LESS_THAN_X_THREAT_ADDED" caused))
            , wAtMost = Just (Fixed (tension (override "TRIGGER_MORE_THAN_X_THREAT_ADDED" caused Corrected
                { gameSays = "Caused more than $THREAT|%H0$ World Tension", weSay = "Caused at most $THREAT|%H0$ World Tension" })))
            , wAtLeast = Just (Fixed (tension (override "TRIGGER_LESS_THAN_X_THREAT_ADDED" caused Corrected
                { gameSays = "Caused less than $THREAT|%H0$ World Tension", weSay = "Caused at least $THREAT|%H0$ World Tension" }))) })
      -- Traits and roles of characters. The game names the character, who is
      -- whoever the statement stands in unless it names one, and puts what a
      -- trait grants after its line, where here that is written under it.
    , ("add_country_leader_trait", leaderTrait "EFFECT_ADD_COUNTRY_LEADER_TRAIT"
            "$LEADER|H$ gains: $TRAIT$" "Country leader gains: $TRAIT|H$")
    , ("remove_country_leader_trait", leaderTrait "EFFECT_REMOVE_COUNTRY_LEADER_TRAIT"
            "$LEADER|H$ loses: $TRAIT$" "Country leader loses: $TRAIT|H$")
    , ("add_unit_leader_trait", unitTrait "EFFECT_ADD_UNIT_LEADER_TRAIT"
            "Gains $TRAITNAME|Y$\n$TRAITMODIFIER$" "Gains $TRAITNAME|Y$")
    , ("remove_unit_leader_trait", unitTrait "EFFECT_REMOVE_UNIT_LEADER_TRAIT"
            "Loses $TRAITNAME|Y$\n$TRAITMODIFIER$" "Loses $TRAITNAME|Y$")
    , ("add_timed_unit_leader_trait", readAs (ReadBlock Nothing [Field "trait" (FieldTrait UnitTrait), Field "days" FieldNumber]) $
            Plain (Fixed (override "EFFECT_ADD_UNIT_LEADER_TRAIT_WITH_DURATION"
                [("TRAITNAME", SlotField "trait"), ("NUMDAYS", SlotField "days")] Corrected
                { gameSays = "Gains $TRAITNAME|H$ for $NUMDAYS|H$ days.\n$TRAITMODIFIER$"
                , weSay = "Gains $TRAITNAME|H$ for $NUMDAYS|H$ days" })))
    , ("add_trait", characterTrait "EFFECT_ADD_TRAIT" "gains")
    , ("remove_trait", characterTrait "EFFECT_REMOVE_TRAIT" "loses")
    , ("remove_country_leader_role", readAs (ReadBlock Nothing [Field "character" FieldCharacter, Field "ideology" FieldParty]) $
            Plain (ByKnown (SlotField "character")
                (Fixed (sentence "EFFECT_REMOVE_COUNTRY_LEADER_ROLE" [("NAME", SlotField "character"), ("IDEOLOGY", SlotField "ideology")]))
                (Fixed (override "EFFECT_REMOVE_COUNTRY_LEADER_ROLE" [("IDEOLOGY", SlotField "ideology")] Corrected
                    { gameSays = "$NAME|Y$ leaves the $IDEOLOGY|Y$ party.", weSay = "Leaves the $IDEOLOGY|Y$ party" }))))
    , ("remove_advisor_role", readAs (ReadBlock Nothing [Field "character" FieldCharacter, Field "slot" FieldName]) $
            Plain (ByKnown (SlotField "character")
                (Fixed (sentence "EFFECT_REMOVE_ADVISOR_ROLE" [("NAME", SlotField "character"), ("TYPE", SlotField "slot")]))
                (Fixed (override "EFFECT_REMOVE_ADVISOR_ROLE" [("TYPE", SlotField "slot")] Corrected
                    { gameSays = "$NAME|H$ stops being a $TYPE$.\n", weSay = "Stops being a $TYPE$" }))))
      -- A character made a commander. The block goes on to give their skills
      -- and traits, which are theirs whatever they command and are written
      -- where the character is.
    , ("add_field_marshal_role", commander "a Field Marshal")
    , ("create_field_marshal", commander "a Field Marshal")
    , ("add_corps_commander_role", commander "a General")
    , ("create_corps_commander", commander "a General")
    , ("add_naval_commander_role", commander "a naval commander")
    , ("create_navy_leader", commander "a naval commander")
    , ("add_ace", readAs (ReadBlock Nothing
                [Field "name" FieldText, Field "callsign" FieldText, Field "surname" FieldText, unsaid "type", unsaid "is_female"]) $
            -- The game colours the three names apart, with the callsign in
            -- quotes: bold that opens or shuts on a quote is no bold the wiki
            -- can read.
            Plain (Fixed (override "EFFECT_ADD_ACE"
                [("NAME", SlotField "name"), ("CALLSIGN", SlotField "callsign"), ("SURNAME", SlotField "surname")] Corrected
                { gameSays = "$NAME|Y$ '$CALLSIGN|Y$' $SURNAME|Y$ becomes a flying Ace.\n"
                , weSay = "§Y$NAME$ '$CALLSIGN$' $SURNAME$§! becomes a flying Ace." })))
    , ("set_country_leader_name", readAs (ReadBlock Nothing [Field "name" FieldName, Field "ideology" FieldName]) $
            Plain (ByKnown (SlotField "ideology")
                (Fixed (ours "The leader of the ''$IDEOLOGY$'' party is renamed ''\x201C$NAME$\x201D''"
                    [("IDEOLOGY", SlotField "ideology"), ("NAME", SlotField "name")]))
                (Fixed (ours "The country leader is renamed ''\x201C$NAME$\x201D''" [("NAME", SlotField "name")]))))
      -- Buildings, decryption, resistance and licences.
    , ("add_offsite_building", readAs (ReadBlock Nothing [Field "type" FieldBuilding, Field "level" FieldNumber, unsaid "instant_build"]) $
            -- Script takes offmap buildings away by adding a negative number of
            -- them, which the game's line would write as a gain, in green.
            Plain (BySign (SlotField "level")
                (sentence "EFFECT_ADD_OFFSITE_BUILDING" [("NUMBER", SlotField "level"), ("BUILDING", SlotField "type")])
                (ours "Remove $NUMBER|R$ offmap $BUILDING|Y$" [("NUMBER", SlotField "level"), ("BUILDING", SlotField "type")])))
      -- The game says where a building is taken from; with no province named
      -- that is the state the effect stands in, which the line above it names.
    , ("remove_building", readAs (ReadBlock Nothing [Field "type" FieldBuilding, Field "level" FieldNumber, Field "province" FieldProvince]) $
            Plain (ByKnown (SlotField "province")
                (Fixed (sentence "EFFECT_REMOVE_BUILDING"
                    [("NUMBER", SlotField "level"), ("BUILDING", SlotField "type"), ("LOCATION", SlotField "province")]))
                (Fixed (override "EFFECT_REMOVE_BUILDING" [("NUMBER", SlotField "level"), ("BUILDING", SlotField "type")] Corrected
                    { gameSays = "Remove $NUMBER|Y$ $BUILDING|Y$ in $LOCATION|Y$.", weSay = "Remove $NUMBER|Y$ $BUILDING|Y$" }))))
    , ("add_decryption", readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "ratio" FieldNumber, Field "amount" FieldNumber]) $
            Plain (ByKnown (SlotField "ratio")
                (Fixed (sentence "EFFECT_ADD_DECRYPTION_RATIO" [("COUNTRY", SlotField "target"), ("RATIO", SlotField "ratio")]))
                (Fixed (sentence "EFFECT_ADD_DECRYPTION" [("COUNTRY", SlotField "target"), ("AMOUNT", SlotField "amount")]))))
      -- The game draws the resource as a frame of a strip of icons, where the
      -- wiki draws the resource's own icon.
    , ("modify_building_resources", readAs (ReadBlock Nothing
                [Field "building" FieldBuilding, Field "resource" FieldResource, Field "amount" FieldNumber]) $
            Plain (Fixed (override "EFFECT_MODIFY_BUILDING_RESOURCES"
                [("BUILDING", SlotField "building"), ("AMOUNT", SlotField "amount"), ("RESOURCE", SlotField "resource")] Corrected
                { gameSays = "Modify $BUILDING|H$ resource output by: $AMOUNT|+=$£resources_strip|$FRAME$."
                , weSay = "Modify $BUILDING|H$ resource output by: $AMOUNT|+=$ $RESOURCE$" })))
    , ("force_enable_resistance", forced "on")
    , ("force_disable_resistance", forced "off")
    , ("has_license", readAs (ReadBlock Nothing
                [ Field "from" FieldCountry, Field "archetype" (FieldAs "equipment.type" FieldName)
                , Field "equipment" (FieldBlock [Field "type" FieldName, Field "*" FieldUnsaid]) ]) $
            Polar
                (Just (ByKnown (SlotField "from")
                    (Fixed (sentence "TRIGGER_HAS_LICENSE_FROM" [("EQUIPMENT", SlotField "equipment.type"), ("COUNTRY", SlotField "from")]))
                    (Fixed (ours "Has a license for ''$NAME$''" [("NAME", SlotField "equipment.type")]))))
                (Just (ByKnown (SlotField "from")
                    (Fixed (sentence "TRIGGER_HAS_NOT_LICENSE_FROM" [("EQUIPMENT", SlotField "equipment.type"), ("COUNTRY", SlotField "from")]))
                    (Fixed (ours "Does ''not'' have a license for ''$NAME$''" [("NAME", SlotField "equipment.type")])))))
      -- Statements read by handlers of their own, which work out what fills
      -- the game's words: a list of provinces, an opinion modifier's value,
      -- how long an idea lasts.
      --
      -- A building put up in provinces the script names. The game says only
      -- "in a province in the state", where our words say which (a guess that
      -- the game uses these keys for every choice of province, never checked
      -- in the game).
    , ("add_building_construction", entryFilling ["level", "type", "provinces", "instant"] $
            Plain (ByKnown (SlotField "instant")
                (construction "EFFECT_ADD_BUILDING_CONSTRUCTION_INSTANT" "Add")
                (construction "EFFECT_ADD_BUILDING_CONSTRUCTION" "Start construction of")))
      -- Opinion modifiers, named and valued by the wiki's opinion template.
      -- How many years one lasts the game's words do not say. A modifier
      -- that moves trade, not opinion, the handler words its own way.
    , ("add_opinion_modifier", entryFilling opinionFields $ Plain (ByKnown (SlotField "years")
            (Fixed (opinionOf (override "EFFECT_ADD_OPINION" opinionBinds Corrected
                { gameSays = "Gains $NAME|H$ (Opinion of @$TAG$$TARGET|Y$ $TRUST$.)"
                , weSay = "Gains $NAME|H$ for $YEARS$ years (Opinion of @$TAG$$TARGET|Y$ $TRUST$.)" })))
            (Fixed (opinionOf (sentence "EFFECT_ADD_OPINION" (take 3 opinionBinds))))))
    , ("reverse_add_opinion_modifier", entryFilling opinionFields $ Plain (ByKnown (SlotField "years")
            (Fixed (opinionOf (override "EFFECT_REVERSE_ADD_OPINION" opinionBinds Corrected
                { gameSays = "@$TAG$$TARGET|UY$ gains $NAME|H$ (Opinion of them changed by $TRUST$.)"
                , weSay = "@$TAG$$TARGET|UY$ gains $NAME|H$ for $YEARS$ years (Opinion of them changed by $TRUST$.)" })))
            (Fixed (opinionOf (sentence "EFFECT_REVERSE_ADD_OPINION" (take 3 opinionBinds))))))
    , ("remove_opinion_modifier", entryFilling opinionFields $
            Plain (Fixed (opinionOf (sentence "EFFECT_REMOVE_OPINION" (take 3 opinionBinds)))))
      -- Bonuses good for so many uses. The game fills $USES$ with text it
      -- keeps out of its localization; "2x" in bold stands in for it.
    , ("add_tech_bonus", entryFilling ["uses", "uses_prefix", "list", "bonus", "ahead_reduction"] $
            Plain (ByKnown (SlotField "bonus")
                (ByKnown (SlotField "ahead_reduction")
                    (Fixed (sentence "EFFECT_ADD_TECH_BONUS"
                        [("AHEAD", SlotField "ahead_reduction"), ("BONUS", SlotField "bonus"), ("USES", SlotField "uses"), ("LIST", SlotField "list")]))
                    (Fixed (sentence "EFFECT_ADD_TECH_BONUS_BONUS_ONLY"
                        [("USES", SlotField "uses_prefix"), ("BONUS", SlotField "bonus"), ("LIST", SlotField "list")])))
                (Fixed (sentence "EFFECT_ADD_TECH_BONUS_AHEAD_ONLY"
                    [("USES", SlotField "uses_prefix"), ("AHEAD", SlotField "ahead_reduction"), ("LIST", SlotField "list")]))))
    , ("add_doctrine_cost_reduction", entryFilling ["uses", "uses_prefix", "cost_reduction", "list"] $
            effect "EFFECT_ADD_DOCTRINE_COST_REDUCTION"
                [("USES", SlotField "uses_prefix"), ("REDUCTION", SlotField "cost_reduction"), ("LIST", SlotField "list")])
      -- A heading with a line under it for each thing set. The game's line
      -- for how often elections are held says "years" of what script gives in
      -- months; ours gives the time it comes to.
    , ("set_politics", entryFilling ["ruling_party", "elections_allowed", "election_frequency"] $
            Listed (Fixed (sentence "EFFECT_SET_POLITICS" []))
                [ (SlotField "ruling_party", Fixed (sentence "EFFECT_SET_POLITICS_RULING_PARTY" [("PARTY", SlotField "ruling_party")]))
                , (SlotField "elections_allowed", ByWord (SlotField "elections_allowed")
                    [ ("yes", Fixed (sentence "EFFECT_SET_POLITICS_ELECTIONS" []))
                    , ("no", Fixed (sentence "EFFECT_SET_POLITICS_NO_ELECTIONS" [])) ]
                    (Fixed (sentence "EFFECT_SET_POLITICS_ELECTIONS" [])))
                , (SlotField "election_frequency", Fixed (override "EFFECT_SET_POLITICS_ELECTION_FREQUENCY" [("MONTHS", SlotField "election_frequency")] Corrected
                    { gameSays = "Elections will take place every $MONTHS|H$ years.", weSay = "Elections will take place every $MONTHS|H$" })) ])
      -- Headings, with the handler's own lines under them for whatever
      -- script names: each party, each rule.
    , ("set_popularities", entry $ Header (Fixed (sentence "EFFECT_SET_POPULARITIES" [])))
    , ("set_rule", entry $ Header (Fixed (sentence "EFFECT_SET_RULE" [])))
      -- Equipment, named with the variant script names where it names one.
      -- The game's "on gaining technology" lines are for a type not yet
      -- researched, which only the running game can tell; and its role lines
      -- name a role it picks for itself. These are written with the plain
      -- lines, with the modules and upgrades under them in words of ours.
    , ("create_equipment_variant", entryFilling ["name", "type"] $ Plain (ByKnown (SlotField "name")
            (Fixed (sentence "EFFECT_CREATE_EQUIPMENT_VARIANT_LEGACY" [("NAME", SlotField "name"), ("TYPE", SlotField "type")]))
            (Fixed (sentence "EFFECT_CREATE_EQUIPMENT_VARIANT_LEGACY_NO_NAME" [("TYPE", SlotField "type")]))))
      -- Script takes equipment away by adding a negative amount, which the
      -- game's line would write as added.
    , ("add_equipment_to_stockpile", entryFilling ["amount", "type", "producer", "removed"] $ Plain (ByKnown (SlotField "removed")
            (stockpile "removed from")
            (stockpile "added to")))
    , ("add_equipment_production", entryFilling ["equipment", "requested_factories", "creator", "name", "progress", "efficiency"] $
            Listed (Fixed (sentence "EFFECT_ADD_EQUIPMENT_PRODUCTION" [("EQUIPMENT", SlotField "equipment")]))
                [ (SlotField "requested_factories", Fixed (ours "Factories: '''$NUM$'''" [("NUM", SlotField "requested_factories")]))
                , (SlotField "creator", Fixed (ours "Designed by $COUNTRY$" [("COUNTRY", SlotField "creator")]))
                , (SlotField "name", Fixed (ours "Named ''$NAME$''" [("NAME", SlotField "name")]))
                , (SlotField "progress", Fixed (ours "Already $NUM|%0H$ built" [("NUM", SlotField "progress")]))
                , (SlotField "efficiency", Fixed (ours "Production efficiency: $NUM|%0H$" [("NUM", SlotField "efficiency")])) ])
      -- Which equipment goes first is a guess from the keys' names: old
      -- first where script says so, new first where it says not, and the
      -- game's own order where it says nothing.
    , ("send_equipment", entryFilling ["amount", "type", "target", "sort"] $ Plain (ByWord (SlotField "sort")
            [ ("old", Fixed (sentence "EFFECT_SEND_EQUIPMENT_OLD" sent))
            , ("new", Fixed (sentence "EFFECT_SEND_EQUIPMENT_NEW" sent)) ]
            (Fixed (sentence "EFFECT_SEND_EQUIPMENT_NO_SORT" sent))))
      -- Ideas held for a time. The game writes what an idea grants inside
      -- its line, and here that is written under it; it gives the date a
      -- run ends on, which script does not.
    , ("add_timed_idea", entryFilling ["idea", "time", "shortened"] $ Plain (Fixed (override "EFFECT_ADD_TIMED_IDEA"
            [("IDEA", SlotField "idea"), ("TIME_DESC", SlotField "time")] Corrected
            { gameSays = "Gains '$IDEA|H$' which grants ($DESC$) for $TIME_DESC$.\n", weSay = "Gains $IDEA|H$ for $TIME_DESC|H$" })))
    , ("modify_timed_idea", entryFilling ["idea", "time", "shortened"] $ Plain (ByKnown (SlotField "shortened")
            (Fixed (override "EFFECT_MODIFY_TIMED_IDEA_DECREASE" [("IDEA", SlotField "idea"), ("TIME_DESC", SlotField "time")] Corrected
                { gameSays = "Decrease duration of '$IDEA|H$' until $DATE$ (§H-§!$TIME_DESC$).\n"
                , weSay = "Decrease duration of $IDEA|H$ by $TIME_DESC|H$" }))
            (Fixed (override "EFFECT_MODIFY_TIMED_IDEA_INCREASE" [("IDEA", SlotField "idea"), ("TIME_DESC", SlotField "time")] Corrected
                { gameSays = "Increase duration of '$IDEA|H$' until $DATE$ (§H+§!$TIME_DESC$).\n"
                , weSay = "Increase duration of $IDEA|H$ by $TIME_DESC|H$" }))))
      -- One idea swapped for another, or for a version of itself. What the
      -- new one grants is written under the line in full, which is more than
      -- the change the game's "Effective change" and "modify it by" announce;
      -- and the length a run comes to the game works out as it goes.
    , ("swap_ideas", entryFilling ["remove_idea", "add_idea", "same", "days", "add_days", "clear_days"] $ Plain (ByKnown (SlotField "same")
            (swapped
                ("EFFECT_SWAP_IDEAS_MODIFY", "Modify $REMOVE|Y$ by", "Modify $REMOVE|Y$")
                ("EFFECT_SWAP_IDEAS_MODIFY_AND_SET_DURATION", "Set a duration of $DAYS|H$ days for $REMOVE|Y$ and modify it by"
                    , "Set a duration of $DAYS|H$ days for $REMOVE|Y$ and modify it")
                ("EFFECT_SWAP_IDEAS_MODIFY_AND_REMOVE_DURATION", "Remove the duration of $REMOVE|Y$ and modify it by"
                    , "Remove the duration of $REMOVE|Y$ and modify it")
                ("EFFECT_SWAP_IDEAS_MODIFY_AND_ADD_DURATION"
                    , "Modify the duration of $REMOVE|Y$ by $DAYS_MODIFIED|H$ days (to $DAYS|H$ days) and modify the idea by"
                    , "Modify the duration of $REMOVE|Y$ by $DAYS_MODIFIED|H$ days and modify the idea"))
            (swapped
                ("EFFECT_SWAP_IDEAS_REPLACE", "Replace $REMOVE|Y$ with $ADD|Y$\nEffective change:", "Replace $REMOVE|Y$ with $ADD|Y$")
                ("EFFECT_SWAP_IDEAS_REPLACE_AND_SET_DURATION"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and set a duration of $DAYS|H$ days for new idea.\nEffective change:"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and set a duration of $DAYS|H$ days for new idea")
                ("EFFECT_SWAP_IDEAS_REPLACE_AND_CLEAR_DURATION"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and remove its duration.\nEffective change:"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and remove its duration")
                ("EFFECT_SWAP_IDEAS_REPLACE_AND_ADD_DURATION"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and modify the idea duration by $DAYS_MODIFIED|H$ days (to $DAYS|H$ days).\nEffective change:"
                    , "Replace $REMOVE|Y$ with $ADD|Y$ and modify the idea duration by $DAYS_MODIFIED|H$ days"))))
      -- Roles given to a character, the character named where script names
      -- one and otherwise the one the statement stands in, named by the line
      -- above. What the role grants is written under the line, where the game
      -- writes it inside.
    , ("add_country_leader_role", entryFilling ["character", "ideology", "promote_leader"] $ Plain (ByKnown (SlotField "promote_leader")
            (leaderRole "EFFECT_ADD_COUNTRY_LEADER_ROLE_PROMOTE" "becomes leader for")
            (leaderRole "EFFECT_ADD_COUNTRY_LEADER_ROLE" "becomes a member of")))
    , ("add_advisor_role", entryFilling ["character", "slot", "activate"] $ Plain (ByKnown (SlotField "activate")
            (advisorRole "EFFECT_ADD_ADVISOR_ROLE_APPOINT" "$TYPE$ with the effect:\n$DESC$\nand is directly hired.\n"
                "$TYPE$ and is directly hired, with the effect:")
            (advisorRole "EFFECT_ADD_ADVISOR_ROLE" "$TYPE$ with the effect:\n$DESC$\n" "$TYPE$ with the effect:")))
      -- What the advisor stops granting is not written.
    , ("deactivate_advisor", entry $ Plain (Fixed (override "EFFECT_DEACTIVATE_ADVISOR" named Corrected
            { gameSays = "Remove advisor $NAME|H$ losing the effect\n$DESC$\n", weSay = "Remove advisor $NAME|H$" })))
      -- The game names the leader, who is whoever leads the country the
      -- statement stands in. What the new trait grants is written under the
      -- line in full, which is more than the change the game announces. That
      -- swap_country_leader_traits shares the game's keys with
      -- swap_ruler_traits is a guess: it has none of its own.
    , ("swap_ruler_traits", swapTraits)
    , ("swap_country_leader_traits", swapTraits)
      -- Equipment in the stockpile, the field's name being the equipment.
      -- The game has words for at least and at most.
    , ("has_equipment", entryFilling ["amount", "type"] $ Counted (SlotField "amount") Nothing Nothing
            (Just (Fixed (sentence "TRIGGER_AT_LEAST_HAS_EQUIPMENT" [("AMOUNT", SlotField "amount"), ("TYPE", SlotField "type")])))
            (Just (Fixed (sentence "TRIGGER_AT_MOST_HAS_EQUIPMENT" [("AMOUNT", SlotField "amount"), ("TYPE", SlotField "type")])))
            Nothing)
      -- Collections, named by the game's name for each. The game counts a
      -- size compared with ">" as at least it, and its line gives the size
      -- now, which a wiki page cannot.
    , ("has_resources_in_collection", entryFilling ["amount", "resource", "collection"] $ comparedIn $ \(word, _) -> Fixed
            ((sentence "TRIGGER_HAVE_RESOURCES_IN_COLLECTION"
                [("AMOUNT", SlotField "amount"), ("RESOURCE", SlotField "resource"), ("COLLECTION", SlotField "collection")])
                { sParts = [("SIGN", label word)] }))
    , ("collection_size", entryFilling ["input", "value"] $ comparedIn $ \(word, text) -> Fixed
            ((override "TRIGGER_COLLECTION_SIZE_INLINE" [("COLLECTION", SlotField "input")] Corrected
                { gameSays = "Number of $COLLECTION|H$ ($VALUE|H$) is $CONSTRAINT$", weSay = "Number of $COLLECTION|H$ is $CONSTRAINT$ $SIZE|H$" })
                { sBinds = [("COLLECTION", SlotField "input"), ("SIZE", SlotField "value")]
                , sParts = [("CONSTRAINT", override word [] Corrected { gameSays = text, weSay = T.toLower text })] }))
      -- A railway from where it starts to where it ends; one that runs along
      -- a path, from the first province of it to the last.
    , ("build_railway", entryFilling ["level", "from", "to"] $ Plain (Fixed
            ((sentence "EFFECT_BUILD_RAILWAY" [("LEVEL", SlotField "level"), ("FROM", SlotField "from"), ("TO", SlotField "to")])
                { sIcons = [("railway", "railway")] })))
      -- Mastery, and which part of the doctrine tree it goes to, which the
      -- game's words leave out. The game draws mastery with an icon of its
      -- own, where the wiki draws its icon template.
    , ("add_mastery", entryFilling ["amount", "days", "target"] $ Plain (Fixed (mastery "ADD_MASTERY_EFFECT"
            "Add $AMOUNT|H0$ £doctrine_mastery §HMastery§!" "Add $AMOUNT|H0$ §HMastery§! to $TARGET$"
            [("AMOUNT", SlotField "amount")])))
    , ("add_daily_mastery", entryFilling ["amount", "days", "target"] $ Plain (Fixed (mastery "ADD_DAILY_MASTERY_EFFECT"
            "Add $AMOUNT|H2$ £doctrine_mastery §HMastery§! per day for $DAYS|H$ days"
            "Add $AMOUNT|H2$ §HMastery§! per day for $DAYS|H$ days to $TARGET$"
            [("AMOUNT", SlotField "amount"), ("DAYS", SlotField "days")])))
    , ("add_mastery_bonus", entryFilling ["bonus", "days", "target"] $ Plain (Fixed (mastery "ADD_MASTERY_BONUS_EFFECT"
            "Add a $BONUS|+=%2$ £doctrine_mastery §HMastery§! bonus for $DAYS|H$ days"
            "Add a $BONUS|+=%2$ §HMastery§! bonus for $DAYS|H$ days to $TARGET$"
            [("BONUS", SlotField "bonus"), ("DAYS", SlotField "days")])))
      -- Balances of power. The game names the country they are in, which is
      -- the one the statement stands in, and works out where a move leaves
      -- the balance, which only the running game can.
    , ("has_power_balance", entryFilling ["id"] $ polar
            (override "TRIGGER_HAS_POWER_BALANCE" [("POWER_BALANCE", SlotField "id")] Corrected
                { gameSays = "$POWER_BALANCE|Y$ is active in [root.GetName]", weSay = "$POWER_BALANCE|Y$ is active" })
            (override "TRIGGER_HAS_NOT_POWER_BALANCE" [("POWER_BALANCE", SlotField "id")] Corrected
                { gameSays = "$POWER_BALANCE|Y$ is not active in [root.GetName]", weSay = "$POWER_BALANCE|Y$ is not active" }))
    , ("remove_power_balance", entryFilling ["id"] $ Plain (Fixed
            (override "EFFECT_REMOVE_POWER_BALANCE" [("POWER_BALANCE", SlotField "id")] Corrected
                { gameSays = "$POWER_BALANCE|Y$ ends in [root.GetName]", weSay = "$POWER_BALANCE|Y$ ends" })))
    , ("add_power_balance_value", entryFilling ["id", "trend", "value", "tooltip_side"] $ Plain (ByKnown (SlotField "tooltip_side")
            (Fixed (balanceMoved "The $POWER_BALANCE|Y$ moves $TREND$$PERCENT|%1Y$ towards the side of $SIDE|Y$"
                [("SIDE", SlotField "tooltip_side")]))
            (Fixed (balanceMoved "The $POWER_BALANCE|Y$ moves $TREND$$PERCENT|%1Y$" []))))
      -- Statements the game has no words for that anyone has found, worded
      -- by us. Focuses first.
    , ("complete_national_focus", readAs ReadFocus $ Plain (Fixed (ours "Complete national focus $FOCUS$" focus)))
    , ("unlock_national_focus", readAs ReadFocus $ Plain (Fixed (ours "Unlock national focus $FOCUS$" focus)))
    , ("uncomplete_national_focus", readAs (ReadBlock Nothing
                [Field "focus" FieldFocus, Field "uncomplete_children" FieldFlag, unsaid "refund_political_power"]) $
            Plain (ByKnown (SlotField "uncomplete_children")
                (Fixed (ours "Uncomplete national focus $FOCUS$ and uncomplete all children focus'" inFocus))
                (Fixed (ours "Uncomplete national focus $FOCUS$" inFocus))))
    , ("focus_progress", readAs (ReadBlock Nothing [Field "focus" FieldFocus, Field "progress" FieldCompared]) $
            oursCompared [("FOCUS", SlotField "focus"), ("VAL", SlotField "progress")]
                "Has progressed national focus $FOCUS$ more than $VAL|%0$"
                "Has progressed national focus $FOCUS$ less than $VAL|%0$"
                "Has progressed national focus $FOCUS$ at least $VAL|%0$"
                "Has progressed national focus $FOCUS$ at most $VAL|%0$")
      -- Decisions and missions, named as links to them.
      -- What the decision does when taken stays on the decision's own page,
      -- which the line links to; what it grants while it runs is written
      -- under the line where script asks the game to show it.
    , ("unlock_decision_tooltip", readAs (ReadBlock (Just "decision")
                [Field "decision" FieldDecision, unsaid "show_effect_tooltip", Field "show_modifiers" FieldShowsModifiers]) $
            Plain (Fixed (ours "Unlock the '''$NAME$''' decision" [("NAME", SlotField "decision")])))
    , ("remove_decision_on_cooldown", readAs (ReadBlock (Just "decision") [Field "decision" FieldDecision]) $
            Plain (Fixed (ours "Take Decision ''“$NAME$”'' off cooldown" [("NAME", SlotField "decision")])))
    , ("add_days_mission_timeout", readAs (ReadBlock Nothing [Field "mission" FieldDecision, Field "days" FieldNumber]) $
            lengthened "mission" (\how days -> how <> " the duration of the mission ''“$NAME$”'' by " <> days <> " days"))
    , ("add_days_remove", readAs (ReadBlock Nothing [Field "decision" FieldDecision, Field "days" FieldNumber]) $
            lengthened "decision" (\how days -> how <> " the duration of the ''“$NAME$”'' decision by " <> days <> " days"))
      -- Politics. A change in popularity is of the belief, drawn as its icon;
      -- a pronoun in its place stands for whichever party rules.
    , ("add_popularity", readAs (ReadBlock Nothing [Field "ideology" FieldIdeology, Field "popularity" FieldNumber]) $
            Plain (ByKnown (SlotField "ideology")
                (Fixed (ours "Change in popularity of $IDEOLOGY$: $VAL|+=%$" [("IDEOLOGY", SlotField "ideology"), ("VAL", SlotField "popularity")]))
                (Fixed (ours "Change in popularity of our current ruling party: $VAL|+=%$" [("VAL", SlotField "popularity")]))))
    , ("add_autonomy_score", autonomy "$VAL|+=2$")
    , ("add_autonomy_ratio", autonomy "$VAL|+=%$")
    , ("has_doctrine", entry $ polar (ours "Has the doctrine $NAME$" named) (ours "Does ''not'' have the doctrine $NAME$" named))
      -- Opened or ended, with active = no ending it.
    , ("diplomatic_relation", readAs (ReadBlock Nothing [Field "country" FieldCountry, Field "relation" FieldText, Field "active" FieldYesNo]) $
            Plain (ByWord (SlotField "relation")
                [ ("non_aggression_pact", relationSet "Enters a {{icon|nap|1}} with $COUNTRY$" "Disbands the {{icon|nap|1}} with $COUNTRY$")
                , ("guarantee", relationSet "Guarantee $COUNTRY$" "Revokes guarantee for $COUNTRY$")
                , ("puppet", relationSet "Becomes a subject of $COUNTRY$" "Is no longer a subject of $COUNTRY$")
                , ("military_access", relationSet "Grants military access for $COUNTRY$" "Revokes military access for $COUNTRY$")
                , ("docking_rights", relationSet "Grants docking rights for $COUNTRY$" "Revokes docking rights for $COUNTRY$") ]
                (Fixed (ours "<!-- Check Script -->$COUNTRY$" relationWith))))
      -- Resistance started outright, or by an occupier.
    , ("start_resistance", entry $ Plain (ByKnown SlotCountry
            (Fixed (ours "Initialize Resistance Activity by $COUNTRY$" country))
            (ByWord SlotOption [("no", Fixed (ours "Disable Resistance Activity" []))]
                (Fixed (ours "Initialize Resistance Activity" [])))))
      -- Ideas, organizations and autonomy.
    , ("complete_mio_trait", entry $ Plain (Fixed (ours "Complete the trait $NAME$" named)))
    , ("amount_taken_ideas", entry $ oursCounted SlotNumber [("NUM", SlotNumber), ("NAME", SlotName)]
            "Has more than '''$NUM$''' $NAME$ ideas" "Has fewer than '''$NUM$''' $NAME$ ideas"
            "Has at least '''$NUM$''' $NAME$ ideas" "Has at most '''$NUM$''' $NAME$ ideas"
            "Has exactly '''$NUM$''' $NAME$ ideas")
      -- An autonomy level is ranked against the subject's own; with an @=@ it
      -- is that level itself.
    , ("compare_autonomy_state", entry $ oursCounted SlotName named
            "Is more autonomous than ''$NAME$''" "Is less autonomous than ''$NAME$''"
            "Is at least as autonomous as ''$NAME$''" "Is at most as autonomous as ''$NAME$''"
            "Is at the autonomy level ''$NAME$''")
      -- States, provinces and buildings. Free slots compared with more than a
      -- number are said as at least the next one, and an @=@, which the game
      -- reads as at least, is said that way too.
    , ("free_building_slots", readAs (ReadBlock Nothing
                [Field "building" FieldBuilding, Field "size" FieldCompared, Field "include_locked" FieldFlag, Field "province" FieldProvince]) $
            Counted (SlotField "size") Nothing
                (Just (freeSlots "Can build fewer than '''$N$''' more $BUILDING$"))
                (Just (freeSlots "Can build '''$N$''' more $BUILDING$"))
                (Just (freeSlots "Can build at most '''$N$''' more $BUILDING$"))
                (Just (freeSlots "Can build '''$N$''' more $BUILDING$")))
    , ("any_province_building_level", entry $ Counted SlotNumber
            (Just (anyProvince "more than")) (Just (anyProvince "fewer than"))
            (Just (anyProvince "at least")) (Just (anyProvince "at most")) (Just (anyProvince "exactly")))
    , ("set_building_level", entry $ Plain (ByGiven SlotNumber
            (Fixed (ours "Set $BUILDING$ to level '''$LEVEL$'''$WHERE$" buildingLevel))
            (Fixed (ours "Set $BUILDING$ to level $LEVEL$$WHERE$" buildingLevel))))
    , ("add_victory_points", readAs (ReadBlock Nothing [Field "province" FieldProvince, Field "value" FieldNumber]) $
            Plain (ByGiven (SlotField "value")
                (BySign (SlotField "value") (ours "Add $N$ {{icon|vp|1}} to $PROV$" victoryPoints) (ours "Remove $N$ {{icon|vp|1}} from $PROV$" victoryPoints))
                (Fixed (ours "Add or Remove $N$ {{icon|vp|1}} to $PROV$" victoryPoints))))
    , ("set_victory_points", readAs (ReadBlock Nothing [Field "province" FieldProvince, Field "value" FieldNumber]) $
            Plain (Fixed (ours "Set $N$ {{icon|vp|1}} in $PROV$" victoryPoints)))
    , ("add_province_modifier", entry $ Plain (Fixed (ours "Add the $NAME$$WHERE$" provinceModifier)))
    , ("remove_province_modifier", entry $ Plain (Fixed (ours "Remove the $NAME$$WHERE$" provinceModifier)))
    , ("can_build_railway", entry $ polar
            (ours "Can build {{icon|railway|1}} $ROUTE$" [("ROUTE", SlotName)])
            (ours "Can ''not'' build {{icon|railway|1}} $ROUTE$" [("ROUTE", SlotName)]))
    , ("add_history_entry", readAs (ReadBlock Nothing [Field "key" FieldName, Field "*" FieldUnsaid]) $
            Plain (Fixed (ours "Add the history entry ''“$NAME$”''" [("NAME", SlotField "key")])))
      -- Forces, planes and division templates.
    , ("naval_strength_comparison", entry $ oursCompared
            [("VAL", SlotNumber), ("COUNTRY", SlotCountry), ("WEIGHTS", SlotField "weights")]
            "Estimated navy strength ratio of '''$VAL|%0$''' or more compared to $COUNTRY$$WEIGHTS$"
            "Estimated navy strength ratio of '''$VAL|%0$''' or less compared to $COUNTRY$$WEIGHTS$"
            "Estimated navy strength ratio of '''$VAL|%0$''' or more compared to $COUNTRY$$WEIGHTS$"
            "Estimated navy strength ratio of '''$VAL|%0$''' or less compared to $COUNTRY$$WEIGHTS$")
    , ("num_planes_stationed_in_regions", entry $ oursCounted SlotNumber [("NUM", SlotNumber), ("NAME", SlotName)]
            "Has more than '''$NUM$''' planes based in $NAME$" "Has fewer than '''$NUM$''' planes based in $NAME$"
            "Has at least '''$NUM$''' planes based in $NAME$" "Has at most '''$NUM$''' planes based in $NAME$"
            "Has exactly '''$NUM$''' planes based in $NAME$")
    , ("set_division_template_lock", readAs (ReadBlock Nothing [Field "division_template" FieldText, Field "is_locked" FieldYesNo]) $
            Plain (ByWord (SlotField "is_locked")
                [("no", Fixed (sentence "EFFECT_ENABLE_TEMPLATE_EDITTING" template))]
                (Fixed (sentence "EFFECT_DISABLE_TEMPLATE_EDITTING" template))))
    , ("country_lock_all_division_template", readAs (ReadBlock (Just "is_locked") [Field "is_locked" FieldYesNo, unsaid "desc"]) $
            Plain (ByWord (SlotField "is_locked")
                [("no", Fixed (ours "Enable editing of all templates of this country and training or disbanding units belonging to them" []))]
                (Fixed (ours "Disable editing of all templates of this country and training or disbanding units belonging to them" []))))
    , ("set_division_force_allow_recruiting", readAs (ReadBlock Nothing
                [Field "division_template" FieldText, Field "force_allow_recruiting" FieldYesNo]) $
            Plain (ByWord (SlotField "force_allow_recruiting")
                [("no", Fixed (ours "Divisions of the template ''“$NAME$”'' may ''not'' be recruited whatever the game would otherwise allow" template))]
                (Fixed (ours "Divisions of the template ''“$NAME$”'' may be recruited whatever the game would otherwise allow" template))))
    , ("change_division_template", readAs (ReadBlock (Just "division_template") [Field "division_template" FieldText]) $
            Plain (Fixed (ours "The division changes to the template ''“$NAME$”''" template)))
    , ("add_units_to_division_template", entry $ Plain (Fixed (ours "Add $UNITS$ to the '''$NAME$''' division template"
            [("UNITS", SlotField "units"), ("NAME", SlotName)])))
    , ("create_production_license", readAs (ReadBlock Nothing
                [ Field "target" FieldCountry, Field "cost_factor" FieldNumber, unsaid "new_prioritised"
                , Field "equipment" (FieldBlock [Field "type" FieldName, Field "version_name" FieldText, unsaid "version"]) ]) $
            Plain (ByKnown (SlotField "target") (license "License $COUNTRY$ to build $NAME$") (license "License to build $NAME$")))
      -- Characters.
    , ("set_character_name", entry $ Plain (ByKnown SlotCharacter
            (Fixed (ours "Changes $WHO$'s name to $NAME$" [("WHO", SlotCharacter), ("NAME", SlotName)]))
            (Fixed (ours "Change name to $NAME$" named))))
    , ("add_random_trait", entry $ Plain (Fixed (ours "Gains one of these traits at random: $NAME$" named)))
    , ("set_can_be_fired_in_advisor_role", entry $ Plain (ByKnown SlotCharacter (fired "$WHO$ may") (fired "May")))
      -- Balances of power.
    , ("is_power_balance_in_range", entry $ Polar (Just (ByWord SlotOption
            [ ("right", Fixed (ours "$ID$ is to the {{icon|bop right}}right of the ''“$NAME$”''$RANGEKEY$ range" inRange))
            , ("left", Fixed (ours "$ID$ is to the {{icon|bop left}}left of the ''“$NAME$”''$RANGEKEY$ range" inRange)) ]
            (Fixed (ours "$ID$ is at the ''“$NAME$”''$RANGEKEY$ range" inRange)))) Nothing)
    , ("power_balance_weekly_change", readAs (ReadBlock Nothing [Field "id" FieldName, Field "value" FieldCompared]) $
            oursCounted (SlotField "value") [("NAME", SlotField "id"), ("VAL", SlotField "value")]
                "The weekly change of ''$NAME$'' is more than '''$VAL|%0$'''" "The weekly change of ''$NAME$'' is less than '''$VAL|%0$'''"
                "The weekly change of ''$NAME$'' is at least '''$VAL|%0$'''" "The weekly change of ''$NAME$'' is at most '''$VAL|%0$'''"
                "The weekly change of ''$NAME$'' is exactly '''$VAL|%0$'''")
    , ("has_power_balance_modifier", entry $ polar
            (ours "$ID$ has modifier $NAME$$MODKEY$" balanceModifier)
            (ours "$ID$ does ''not'' have modifier $NAME$$MODKEY$" balanceModifier))
    , ("remove_power_balance_modifier", entry $ Plain (Fixed (ours "Removes modifier ''“$NAME$”''$MODKEY$ from $ID$" balanceModifier)))
      -- When the game was started.
    , ("has_start_date", entry $ oursCounted SlotName [("DATE", SlotName)]
            "Game initially started after $DATE$" "Game initially started before $DATE$"
            "Game initially started no earlier than $DATE$" "Game initially started no later than $DATE$"
            "Game initially started after $DATE$")
      -- The game's line for a decision on another country leaves out which.
    , ("activate_targeted_decision", targetedDecision "EFFECT_ACTIVATE_TARGETED_DECISION" "Activate")
    , ("remove_targeted_decision", targetedDecision "EFFECT_REMOVE_TARGETED_DECISION" "Remove")
      -- Whether the focuses done stay done the game's line does not say.
    , ("load_focus_tree", readAs (ReadBlock (Just "tree") [Field "tree" FieldScriptName, Field "keep_completed" FieldYesNo]) $
            Plain (ByWord (SlotField "keep_completed")
                [ ("yes", Fixed (focusTree ", keeping the focuses already completed"))
                , ("no", Fixed (focusTree ", without keeping the focuses already completed")) ]
                (Fixed (sentence "EFFECT_LOAD_FOCUS_TREE" [("TREE_NAME", SlotField "tree")]))))
      -- A ship is built to the design of the country that creates it unless
      -- script names another. How many, which variant and what name the
      -- game's line does not say, so each has a line of its own under it.
    , ("create_ship", readAs (ReadBlock Nothing
                [ Field "type" FieldName, Field "equipment_variant" FieldText, Field "name" FieldText
                , Field "amount" FieldNumber, Field "creator" FieldCountry, unsaid "exclude_refitting" ]) $
            Listed (ByKnown (SlotField "creator")
                    (Fixed (sentence "EFFECT_CREATE_SHIP" [("VARIANT", SlotField "type"), ("COUNTRY", SlotField "creator")]))
                    (ByKnown SlotScopeCountry
                        (Fixed (sentence "EFFECT_CREATE_SHIP" [("VARIANT", SlotField "type"), ("COUNTRY", SlotScopeCountry)]))
                        (Fixed (override "EFFECT_CREATE_SHIP" [("VARIANT", SlotField "type")] Corrected
                            { gameSays = "Create a $VARIANT|H$ ship from $COUNTRY|H$", weSay = "Create a $VARIANT|H$ ship" }))))
                [ (SlotField "amount", Fixed (ours "Number of ships: $AMOUNT|H$" [("AMOUNT", SlotField "amount")]))
                , (SlotField "equipment_variant", Fixed (ours "Variant: ''$NAME$''" [("NAME", SlotField "equipment_variant")]))
                , (SlotField "name", Fixed (ours "Named ''$NAME$''" [("NAME", SlotField "name")])) ])
      -- The level of autonomy is drawn as its icon, which the game's colour
      -- would draw in bold; the share of autonomy it starts at the game's
      -- line does not give.
    , ("release_autonomy", readAs (ReadBlock Nothing
                [ Field "target" FieldCountry, Field "autonomy_state" FieldNameIcon
                , Field "autonomous_state" (FieldAs "autonomy_state" FieldNameIcon), Field "freedom_level" FieldNumber
                , unsaid "end_wars", unsaid "end_civil_wars", unsaid "release_non_owned_controlled"
                , unsaid "force_change_controller_for_non_ally_controlled" ]) $
            Plain (ByKnown (SlotField "freedom_level")
                (ByNumber (SlotField "freedom_level") [(0, released "Release $COUNTRY|Y$ as $NAME$.")]
                    (released "Release $COUNTRY|Y$ as $NAME$ with $LEVEL|%0H$ {{icon|autonomy|1}} autonomy."))
                (Fixed (released "Release $COUNTRY|Y$ as $NAME$."))))
      -- Units disbanded give their men and equipment back, which units
      -- removed do not; the game's line says only the second. It has no
      -- words for units taken from one state only, or for one division.
    , ("delete_unit", readAs (ReadBlock Nothing deletion) deleteUnits)
    , ("delete_units", readAs (ReadBlock Nothing deletion) deleteUnits)
    , ("delete_unit_template_and_units", readAs (ReadBlock Nothing [Field "division_template" FieldText, Field "disband" FieldFlag]) $
            Plain (ByKnown (SlotField "disband")
                (Fixed (override "EFFECT_DELETE_UNIT_TEMPLATE_AND_UNITS" template Corrected
                    { gameSays = "Delete $NAME|H$ template and remove all units created from this template."
                    , weSay = "Delete $NAME|H$ template and disband all units created from this template." }))
                (Fixed (sentence "EFFECT_DELETE_UNIT_TEMPLATE_AND_UNITS" template))))
      -- The game puts the amount and the resource into its line together, as
      -- one value; here they go in apart, with the resource as its icon and
      -- not in bold. A loss is said by its own words, of the number without
      -- its sign.
    , ("add_resource", readAs (ReadBlock Nothing
                [ Field "type" FieldIcon, Field "amount" FieldNumber, Field "state" FieldState, Field "days" FieldNumber
                , unsaid "show_state_in_tooltip" ]) $
            Plain (ByKnown (SlotField "state")
                (ByKnown (SlotField "days") (resourceChange True True) (resourceChange True False))
                (ByKnown (SlotField "days") (resourceChange False True) (resourceChange False False))))
      -- The game names the country the statement stands in, and says nothing
      -- of a stock that counts only what is extracted or only what is
      -- imported. The resource is drawn as its icon, not in bold.
    , ("has_resources_in_country", readAs (ReadBlock Nothing
                [ Field "resource" FieldIcon, Field "amount" FieldCompared
                , Field "extracted" FieldFlag, Field "only_imported" FieldFlag, unsaid "buildings" ]) $
            Counted (SlotField "amount")
                (Just (resourcesIn "TRIGGER_MORE_THAN_RESOURCES_IN_COUNTRY" "More than"))
                (Just (resourcesIn "TRIGGER_LESS_THAN_RESOURCES_IN_COUNTRY" "Less than"))
                (Just (resourcesIn "TRIGGER_AT_LEAST_RESOURCES_IN_COUNTRY" "At least"))
                (Just (resourcesIn "TRIGGER_AT_MOST_RESOURCES_IN_COUNTRY" "At most"))
                (Just (resourcesIn "" "Exactly")))
      -- The country is the receiver, or failing that the country the
      -- statement stands in; the game's line names no state, which script
      -- may.
    , ("has_resources_rights", readAs (ReadBlock Nothing
                [Field "receiver" FieldCountry, Field "state" FieldState, Field "resources" FieldNames]) $
            Polar (Just (resourceRights True)) (Just (resourceRights False)))
      -- Between two states or two provinces; a railway along a path keeps
      -- the handler's own message.
    , ("has_railway_connection", entry $ Polar
            (Just (Fixed (sentence "TRIGGER_HAS_RAILWAY_CONNECTION" [("START", SlotFrom), ("GOAL", SlotTo)])))
            Nothing)
      -- The game names the country a railway gun belongs to, which is the
      -- one the statement stands in, and a state for where it is made, which
      -- script gives as a province. Which railway gun it is, and its name,
      -- the game's line does not say.
    , ("create_railway_gun", readAs (ReadBlock Nothing [Field "equipment" FieldName, Field "location" FieldProvince, Field "name" FieldText]) $
            Listed (ByKnown (SlotField "location")
                (Fixed (override "EFFECT_CREATE_RAILWAY_GUN_LOCATION" [("EQUIPMENT", SlotField "equipment"), ("LOCATION", SlotField "location")] Corrected
                    { gameSays = "Create a $OWNER|H$ Railway Gun in $STATE|H$\n"
                    , weSay = "Create a Railway Gun ($EQUIPMENT|H$) in $LOCATION|H$" }))
                (Fixed (override "EFFECT_CREATE_RAILWAY_GUN" [("EQUIPMENT", SlotField "equipment")] Corrected
                    { gameSays = "Create a $OWNER|H$ Railway Gun"
                    , weSay = "Create a Railway Gun ($EQUIPMENT|H$)" })))
                [ (SlotField "name", Fixed (ours "Named ''$NAME$''" [("NAME", SlotField "name")])) ])
      -- A balance of power runs from -1 on its left side to 1 on its right.
      -- The game names the side, which only the balance's definition can
      -- tell; here it is said which way the side is. More than a negative
      -- number is less than that much on the left. The game has no words for
      -- either comparison denied.
    , ("power_balance_value", entry $ Compare
            { wMore = BySign SlotNumber (balance "MORE" "more than" "right") (balance "LESS" "less than" "left")
            , wLess = BySign SlotNumber (balance "LESS" "less than" "right") (balance "MORE" "more than" "left")
            , wAtLeast = Just (BySign SlotNumber (balance "LESS" "at least" "right") (balance "MORE" "at most" "left"))
            , wAtMost = Just (BySign SlotNumber (balance "MORE" "at most" "right") (balance "LESS" "at least" "left")) })
      -- Characters, named by handlers in "HOI4.Common". One promoted to lead
      -- a party the statement names, and an operative the game's line says
      -- less of than script does, keep the handler's own message.
    , ("promote_character", entry $ Plain (ByKnown SlotName
            (Fixed (sentence "EFFECT_PROMOTE_CHARACTER" named))
            (Fixed (override "EFFECT_PROMOTE_CHARACTER" [] Corrected
                { gameSays = "$NAME$ becomes country leader", weSay = "Becomes country leader" }))))
    , ("create_operative_leader", entry $ Plain (Fixed (override "EFFECT_CREATE_OPERATIVE_LEADER" named Corrected
            { gameSays = "$NAME|H$ becomes an Operative.\n", weSay = "$NAME|H$ becomes an Operative." })))
    ]
    where
        targetedDecision key verb = readAs (ReadBlock Nothing [Field "target" FieldCountry, Field "decision" FieldDecision]) $
            Plain (ByKnown (SlotField "target")
                (Fixed (override key [("NAME", SlotField "decision"), ("TARGET", SlotField "target")] Corrected
                    { gameSays = verb <> " $NAME|H$", weSay = verb <> " $NAME|H$ on $TARGET$" }))
                (Fixed (sentence key [("NAME", SlotField "decision")])))
        focusTree rest = override "EFFECT_LOAD_FOCUS_TREE" [("TREE_NAME", SlotField "tree")] Corrected
            { gameSays = "Changes the national focus tree to $TREE_NAME|Y$"
            , weSay = "Changes the national focus tree to $TREE_NAME|Y$" <> rest }
        -- Only the placeholders the text names are filled.
        released text = override "EFFECT_RELEASE_AUTONOMY"
            [ b | b@(name, _) <- [("COUNTRY", SlotField "target"), ("NAME", SlotField "autonomy_state"), ("LEVEL", SlotField "freedom_level")]
                , name `elem` placeholderNames text ] Corrected
            { gameSays = "Release $COUNTRY|Y$ as $NAME|H$.", weSay = text }
        deletion = [Field "division_template" FieldText, Field "disband" FieldFlag, Field "state" FieldState, Field "id" FieldScriptName]
        deleteUnits = Plain (ByKnown (SlotField "id")
            (disbanding (\verb -> deleted (verb <> " the division whose id is held in $ID$") [("ID", SlotField "id")]))
            (ByKnown (SlotField "division_template")
                (ByKnown (SlotField "state")
                    (disbanding (\verb -> deleted (verb <> " all units created from $NAME|H$ template in $STATE|H$.") (template ++ [inState])))
                    (ByKnown (SlotField "disband")
                        (Fixed (deleted "Disband all units created from $NAME|H$ template." template))
                        (Fixed (sentence "EFFECT_DELETE_UNITS" template))))
                (ByKnown (SlotField "state")
                    (disbanding (\verb -> deleted (verb <> " all units in $STATE|H$.") [inState]))
                    (disbanding (\verb -> deleted (verb <> " all units.") [])))))
        disbanding line = ByKnown (SlotField "disband") (Fixed (line "Disband")) (Fixed (line "Remove"))
        deleted text binds = override "EFFECT_DELETE_UNITS" binds Corrected
            { gameSays = "Remove all units created from $NAME|H$ template.", weSay = text }
        -- Production of a resource added or removed: in the state named or
        -- the one the statement stands in, for good or for some days.
        resourceChange inAState forDays = BySign (SlotField "amount")
            (resourceLine "ADD" "Add" inAState forDays) (resourceLine "REMOVE" "Remove" inAState forDays)
        resourceLine sign verb inAState forDays =
            override ("EFFECT_" <> sign <> (if forDays then "_TEMPORARY" else "") <> "_RESOURCE" <> (if inAState then "" else "_NO_STATE"))
                ([("AMOUNT", SlotField "amount"), ("RESOURCE", SlotField "type")]
                    ++ [ ("STATE", SlotField "state") | inAState ] ++ [ ("DAYS", SlotField "days") | forDays ])
                Corrected
                { gameSays = verb <> " production of $RESOURCE|H$" <> placed "$STATE$" <> lasting "$DAYS|H$" <> "."
                , weSay = verb <> " production of $AMOUNT|H$ $RESOURCE$" <> placed "$STATE$" <> lasting "$DAYS|H$" <> "." }
            where
                placed st = if inAState then " in " <> st else ""
                lasting days = if forDays then " for " <> days <> " days" else ""
        -- A resource stock compared, in the country the statement stands in.
        -- The game has no words for a stock compared with =; ours follow its
        -- own.
        resourcesIn key word = ByKnown SlotScopeCountry (stock True) (stock False)
            where
                stock inCountry = ByKnown (SlotField "extracted") (Fixed (stockLine inCountry "extracted "))
                    (ByKnown (SlotField "only_imported") (Fixed (stockLine inCountry "imported ")) (Fixed (stockLine inCountry "")))
                stockLine inCountry kind =
                    let binds = [("AMOUNT", SlotField "amount"), ("RESOURCE", SlotField "resource")]
                            ++ [ ("COUNTRY", SlotScopeCountry) | inCountry ]
                        text = word <> " $AMOUNT|H$ " <> kind <> "$RESOURCE$" <> (if inCountry then " in $COUNTRY|H$" else "")
                    in if T.null key then ours text binds
                        else override key binds Corrected
                            { gameSays = word <> " $AMOUNT|H$ $RESOURCE|H$ in $COUNTRY|H$", weSay = text }
        resourceRights holds = ByKnown (SlotField "receiver") (byResources (Just (SlotField "receiver")))
                (ByKnown SlotScopeCountry (byResources (Just SlotScopeCountry)) (byResources Nothing))
            where
                key = if holds then "TRIGGER_HAS_RESOURCES_RIGHT" else "TRIGGER_HAS_NOT_RESOURCES_RIGHT"
                has = if holds then "has" else "does not have"
                byResources who = ByKnown (SlotField "resources") (byState who True) (byState who False)
                byState who res = ByKnown (SlotField "state") (Fixed (rights who res True)) (Fixed (rights who res False))
                rights who res inAState =
                    let binds = [ ("COUNTRY", w) | Just w <- [who] ]
                            ++ [ ("RESOURCES", SlotField "resources") | res ] ++ [ ("STATE", SlotField "state") | inAState ]
                        opening = maybe (T.toTitle has) (const ("$COUNTRY|H$ " <> has)) who
                        text = opening <> " all the rights to " <> (if res then "$RESOURCES|H$" else "the resources")
                            <> (if inAState then " in $STATE$" else "")
                    in if isJust who && res && not inAState then sentence key binds
                        else override key binds Corrected { gameSays = "$COUNTRY|H$ " <> has <> " all the rights to $RESOURCES|H$", weSay = text }
        balance way comparison side = (override ("TRIGGER_POWER_BALANCE_VALUE_" <> way <> "_THAN")
            [("POWER_BALANCE", SlotName), ("PERCENT", SlotNumber)] Corrected
            { gameSays = "The $POWER_BALANCE|Y$ is " <> T.toLower way <> " than $PERCENT|%1Y$ on the $SIDE|Y$ side"
            , weSay = "The $POWER_BALANCE|Y$ is " <> comparison <> " $PERCENT|%1Y$ on the {{icon|bop " <> side <> "}} " <> side <> " side" })
        yesNo holds fails = polar (sentence holds []) (sentence fails [])
        sent = [("AMOUNT", SlotField "amount"), ("EQUIPMENT_NAME", SlotField "type"), ("COUNTRY", SlotField "target")]
        stockpile way = ByKnown (SlotField "producer")
            (Fixed (stocked "EFFECT_ADD_EQUIPMENT_TO_STOCKPILE_FOREIGN_PRODUCER" "$AMOUNT|Y*$ units of $PRODUCER$ $EQUIPMENT|Y$ is " way
                [("AMOUNT", SlotField "amount"), ("PRODUCER", SlotField "producer"), ("EQUIPMENT", SlotField "type")]))
            (Fixed (stocked "EFFECT_ADD_EQUIPMENT_TO_STOCKPILE" "$AMOUNT|Y*$ units of $EQUIPMENT|Y$ is " way
                [("AMOUNT", SlotField "amount"), ("EQUIPMENT", SlotField "type")]))
        stocked key opening way binds
            | way == ("added to" :: Text) = sentence key binds
            | otherwise = override key binds Corrected
                { gameSays = opening <> "added to the national stockpile.", weSay = opening <> way <> " the national stockpile." }
        -- A swap of ideas: plain, with a run set, with its run taken off, and
        -- with its run made longer or shorter.
        swapped plain setDays clearDays addDays =
            ByKnown (SlotField "days") (swapLine setDays)
                (ByKnown (SlotField "clear_days") (swapLine clearDays)
                    (ByKnown (SlotField "add_days") (swapLine addDays) (swapLine plain)))
        swapLine (key, game, ours') = Fixed (override key (filter (namedIn ours') swapBinds) Corrected { gameSays = game, weSay = ours' })
        namedIn text (placeholder, _) = ("$" <> placeholder <> "|") `T.isInfixOf` text
        swapBinds =
            [ ("REMOVE", SlotField "remove_idea"), ("ADD", SlotField "add_idea")
            , ("DAYS", SlotField "days"), ("DAYS_MODIFIED", SlotField "add_days") ]
        leaderRole key verb = ByKnown (SlotField "character")
            (Fixed (sentence key [("NAME", SlotField "character"), ("IDEOLOGY", SlotField "ideology")]))
            (Fixed (override key [("IDEOLOGY", SlotField "ideology")] Corrected
                { gameSays = "$NAME|Y$ " <> verb <> " the $IDEOLOGY|Y$ party.", weSay = T.toTitle (T.take 1 verb) <> T.drop 1 verb <> " the $IDEOLOGY|Y$ party" }))
        advisorRole key gameRest ourRest = ByKnown (SlotField "character")
            (Fixed (override key [("NAME", SlotField "character"), ("TYPE", SlotField "slot")] Corrected
                { gameSays = "$NAME|H$ becomes a " <> gameRest, weSay = "$NAME|H$ becomes a " <> ourRest }))
            (Fixed (override key [("TYPE", SlotField "slot")] Corrected
                { gameSays = "$NAME|H$ becomes a " <> gameRest, weSay = "Becomes a " <> ourRest }))
        swapTraits = entryFilling ["remove", "add", "same"] $ Plain (ByKnown (SlotField "same")
            (Fixed (override "EFFECT_SWAP_RULER_TRAITS_MODIFY" [("REMOVE", SlotField "remove")] Corrected
                { gameSays = "$LEADER|Y$: Modify trait $REMOVE|Y$ by", weSay = "Modify country leader trait $REMOVE|Y$" }))
            (Fixed (override "EFFECT_SWAP_RULER_TRAITS_REPLACE" [("REMOVE", SlotField "remove"), ("ADD", SlotField "add")] Corrected
                { gameSays = "$LEADER|Y$: Replace trait $REMOVE|Y$ with $ADD|Y$\nEffective change:"
                , weSay = "Replace country leader trait $REMOVE|Y$ with $ADD|Y$" })))
        mastery key game ours' binds = (override key (binds ++ [("TARGET", SlotField "target")]) Corrected { gameSays = game, weSay = ours' })
            { sIcons = [("Mastery", "mastery")] }
        balanceMoved ours' binds = override "EFFECT_ADD_POWER_BALANCE_VALUE"
            ([("POWER_BALANCE", SlotField "id"), ("TREND", SlotField "trend"), ("PERCENT", SlotField "value")] ++ binds) Corrected
            { gameSays = "The $POWER_BALANCE|Y$ moves $TREND$$PERCENT|%1Y$ towards the side of $SIDE|Y$ (result: $PREDICTED_VALUE|%1Y$ on the side of $PREDICTED_SIDE|Y$)"
            , weSay = ours' }
        opinionFields = ["modifier", "value", "target", "years"]
        opinionBinds = [("NAME", SlotField "modifier"), ("TARGET", SlotField "target"), ("TRUST", SlotField "value"), ("YEARS", SlotField "years")]
        opinionOf s = s { sIcons = [("Opinion", "Opinion")] }
        construction key verb = ByKnown (SlotField "provinces")
            (Fixed (override (key <> "_PROVINCE") (built ++ [("PROVINCES", SlotField "provinces")]) Corrected
                { gameSays = verb <> " $NUMBER|+$ $BUILDING|Y$ in a province in the state."
                , weSay = verb <> " $NUMBER|+$ $BUILDING|Y$$PROVINCES$" }))
            (Fixed (sentence key built))
            where built = [("NUMBER", SlotField "level"), ("BUILDING", SlotField "type")]
        forced way = readAs (ReadBlock Nothing [Field "occupier" FieldCountry, unsaid "occupied", unsaid "clear"]) $
            Plain (ByKnown (SlotField "occupier")
                (Fixed (ours ("Resistance is forced " <> way <> " in the state while it is occupied by $COUNTRY$") [("COUNTRY", SlotField "occupier")]))
                (Fixed (ours ("Resistance is forced " <> way <> " in the state") [])))
        commander rank = readAs (ReadBlock Nothing
                [Field "character" FieldCharacter, Field "name" (FieldAs "character" FieldCharacter), Field "*" FieldUnsaid]) $
            Plain (ByKnown (SlotField "character")
                (Fixed (ours ("$NAME$ becomes " <> rank) [("NAME", SlotField "character")]))
                (Fixed (ours ("Becomes " <> rank) [])))
        leaderTrait key game without =
            readAs (ReadBlock (Just "trait") [Field "trait" (FieldTrait LeaderTrait), unsaid "ideology"]) $
                Plain (Fixed (override key [("TRAIT", SlotField "trait")] Corrected { gameSays = game, weSay = without }))
        unitTrait key game without =
            readAs (ReadBlock (Just "trait") [Field "trait" (FieldTrait UnitTrait)]) $
                Plain (Fixed (override key [("TRAITNAME", SlotField "trait")] Corrected { gameSays = game, weSay = without }))
        -- A trait gained or lost by a character the statement names, or by
        -- whoever it stands in, and only while they hold an ideology where it
        -- names one, which the game has no words for.
        characterTrait key verb =
            readAs (ReadBlock Nothing
                [Field "trait" (FieldTrait LeaderTrait), Field "character" FieldCharacter, Field "ideology" FieldName, unsaid "slot"]) $
            Plain (ByKnown (SlotField "character")
                (ByKnown (SlotField "ideology")
                    (Fixed (ours ("$NAME|H$ " <> verb <> " $TRAITNAME|Y$ if character's ideology is $IDEOLOGY|Y$") (who ++ what ++ ideology)))
                    (Fixed (override key (who ++ what) Corrected
                        { gameSays = "$NAME|H$ " <> verb <> " $TRAITNAME|Y$\n$TRAITMODIFIER$"
                        , weSay = "$NAME|H$ " <> verb <> " $TRAITNAME|Y$" })))
                (ByKnown (SlotField "ideology")
                    (Fixed (ours (T.toTitle verb <> " $TRAITNAME|Y$ if character's ideology is $IDEOLOGY|Y$") (what ++ ideology)))
                    (Fixed (override key what Corrected
                        { gameSays = "$NAME|H$ " <> verb <> " $TRAITNAME|Y$\n$TRAITMODIFIER$"
                        , weSay = T.toTitle verb <> " $TRAITNAME|Y$" }))))
            where
                who = [("NAME", SlotField "character")]
                what = [("TRAITNAME", SlotField "trait")]
                ideology = [("IDEOLOGY", SlotField "ideology")]
        caused = [("THREAT", SlotNumberAs "%%0")]
        annexes troops = Fixed (override "EFFECT_ANNEX_COUNTRY" [("TARGET", SlotField "target")] Corrected
            { gameSays = "§Y$NAME|U$§! annexes §Y$TARGET$§!.", weSay = "Annexes $TARGET$" <> troops })
        tension s = s { sIcons = [("World Tension", "world tension")] }
        slots s = s { sIcons = [("Building Slots", "building slot")] }
        atWarFor = [("COUNTRY2", SlotField "tag"), ("VALUE", SlotField "months")]
        ofLevel how = ours ("Is a scientist of " <> how <> " level '''$LEVEL$''' in ''$NAME$''")
            [("LEVEL", SlotField "level"), ("NAME", SlotField "specialization")]
        -- A number compared in words of ours, one sentence for each way.
        oursCompared binds more less atLeast atMost = Compare
            { wMore = Fixed (ours more binds), wLess = Fixed (ours less binds)
            , wAtLeast = Just (Fixed (ours atLeast binds)), wAtMost = Just (Fixed (ours atMost binds)) }
        value = [("VALUE", SlotNumber)]
        comparedTo key = sentence key [("VALUE", SlotField "ratio"), ("COUNTRY2", SlotField "tag")]
        -- A share compared: each way's key, its text in the game, and our words
        -- for that comparison denied, kept as an override of the key so that a
        -- rewording of the game's is noticed.
        share binds (more, moreText, atMost) (less, lessText, atLeast) = Compare
            { wMore = Fixed (sentence more binds), wLess = Fixed (sentence less binds)
            , wAtMost = Just (Fixed ((sentence more binds) { sFix = Just Corrected { gameSays = moreText, weSay = atMost } }))
            , wAtLeast = Just (Fixed ((sentence less binds) { sFix = Just Corrected { gameSays = lessText, weSay = atLeast } })) }
        unsaid name = Field name FieldUnsaid
        -- A number compared in words of ours, one sentence for each way, an
        -- @=@ included.
        oursCounted slot binds more less atLeast atMost exactly =
            Counted slot (w more) (w less) (w atLeast) (w atMost) (w exactly)
            where w text = Just (Fixed (ours text binds))
        -- Free building slots: in a province, where one is named, and of
        -- unlocked slots alone unless locked ones are let in.
        freeSlots line = ByKnown (SlotField "province") (unlocked (line <> " in $PROV$")) (unlocked line)
            where
                unlocked text = ByKnown (SlotField "include_locked")
                    (Fixed (oursFrom slotBinds text)) (Fixed (oursFrom slotBinds (text <> " (unlocked slots only)")))
                slotBinds = [("N", SlotField "size"), ("BUILDING", SlotField "building"), ("PROV", SlotField "province")]
        -- Which of the state's provinces count, where the script narrows them.
        -- That no province has fewer than a number is that every one of them
        -- has at least it: under a NOT the comparison turns round, and so
        -- does the "any".
        anyProvince comparison = ByKnown (SlotField "denied") (provinces "Every") (provinces "Any")
            where
                provinces which = ByKnown (SlotField "provinces")
                    (Fixed (oursFrom provinceBinds (which <> " province of the state $WHERE$ has " <> comparison <> " '''$NUM$''' $BUILDING$")))
                    (Fixed (oursFrom provinceBinds (which <> " province of the state has " <> comparison <> " '''$NUM$''' $BUILDING$")))
                provinceBinds = [("WHERE", SlotField "provinces"), ("NUM", SlotNumber), ("BUILDING", SlotName)]
        buildingLevel = [("BUILDING", SlotName), ("LEVEL", SlotNumber), ("WHERE", SlotField "provinces")]
        victoryPoints = [("N", SlotField "value"), ("PROV", SlotField "province")]
        provinceModifier = [("NAME", SlotName), ("WHERE", SlotField "provinces")]
        template = [("NAME", SlotField "division_template")]
        -- A licence, with the version licensed where one is named, and the
        -- cost where it is not the usual one.
        license line = ByKnown (SlotField "equipment.version_name") (costed (line <> " (''$VERSION$'')")) (costed line)
            where
                costed text = ByKnown (SlotField "cost_factor")
                    (ByNumber (SlotField "cost_factor") [(1, oursFrom licensed text)]
                        (oursFrom licensed (text <> ", at '''$COST|%0$''' of the usual cost")))
                    (Fixed (oursFrom licensed text))
                licensed = [ ("COUNTRY", SlotField "target"), ("NAME", SlotField "equipment.type")
                           , ("VERSION", SlotField "equipment.version_name"), ("COST", SlotField "cost_factor") ]
        -- Whether a character may be dismissed from a post: the one named, or
        -- any they hold.
        fired who = ByKnown (SlotField "slot") (dismissed " from the $SLOT$ post") (dismissed " from their advisor post")
            where
                dismissed from = ByWord SlotOption
                    [("no", Fixed (oursFrom firedBinds (who <> " ''not'' be dismissed" <> from)))]
                    (Fixed (oursFrom firedBinds (who <> " be dismissed" <> from)))
                firedBinds = [("WHO", SlotCharacter), ("SLOT", SlotField "slot")]
        inRange = [("ID", SlotField "id"), ("NAME", SlotName), ("RANGEKEY", SlotField "range")]
        balanceModifier = [("ID", SlotField "id"), ("NAME", SlotName), ("MODKEY", SlotField "modifier")]
        inFocus = [("FOCUS", SlotField "focus")]
        -- A decision or mission given longer or shorter to run, by the number
        -- of days given, whose sign a variable does not tell.
        lengthened field line = Plain (ByGiven (SlotField "days")
            (BySign (SlotField "days") (ours (line "Increase" "'''$DAYS$'''") binds) (ours (line "Decrease" "'''$DAYS$'''") binds))
            (Fixed (ours (line "Increase or decrease" "$DAYS$") binds)))
            where binds = [("NAME", SlotField field), ("DAYS", SlotField "days")]
        -- Autonomy gained or lost, with the reason the game gives for it.
        autonomy amount = readAs (ReadBlock Nothing [Field "value" FieldNumber, Field "localization" FieldName]) $
            Plain (ByKnown (SlotField "localization")
                (Fixed (ours ("Add {{icon|Autonomy|1}}: " <> amount <> " (''$NAME$'')") [("VAL", SlotField "value"), ("NAME", SlotField "localization")]))
                (Fixed (ours ("Add {{icon|Autonomy|1}}: " <> amount) [("VAL", SlotField "value")])))
        relationSet opened ended = ByWord (SlotField "active") [("no", Fixed (ours ended relationWith))] (Fixed (ours opened relationWith))
        relationWith = [("COUNTRY", SlotField "country")]
        specialization = ("SPECIALIZATION", SlotField "specialization")
        -- Breakthroughs gained in one specialization, or in every one.
        breakthrough heading line everyLine = readAs (ReadBlock Nothing [Field "specialization" FieldNameOrAll, Field "value" FieldNumber]) $
            Listed (Fixed (sentence heading []))
                [ (SlotField "value", ByKnown (SlotField "specialization")
                    (Fixed (sentence line [specialization, ("AMOUNT", SlotField "value")]))
                    (Fixed (ours everyLine [("AMOUNT", SlotField "value")]))) ]
        -- One side of a border war as it is started: its state, and the
        -- events its country gets as the war ends.
        side = [Field "state" FieldState, Field "on_win" FieldEvent, Field "on_lose" FieldEvent, Field "on_cancel" FieldEvent]
            ++ map unsaid ["num_provinces", "leader_score", "dig_in_factor", "terrain_factor", "modifier"]
        fires field text = (SlotField field, Fixed (ours text [("EVENT", SlotField field)]))
        -- What a size is compared with, and what it is the size of.
        sized = Field "size" FieldCompared
        sizeOf = ("AMOUNT", SlotField "size")
        kind = ("TYPE", SlotField "type")
        inState = ("STATE", SlotField "state")
        against = ("STATE_2", SlotField "border_state")
        deployed word what = manpower
            (sentence "TRIGGER_HAS_COMPARISON_AMOUNT_TYPE" [("AMOUNT", SlotField "amount")])
                { sParts = [("COMPARISON", label word), ("TYPE", what)] }
        ofType typed untyped = ByKnown (SlotField "type") (Fixed typed) (Fixed untyped)
        leastMost atLeast atMost = Counted (SlotField "size") Nothing Nothing (Just atLeast) (Just atMost) Nothing
        leastMostOr atLeast atMost exactly = Counted (SlotField "size") Nothing Nothing (Just atLeast) (Just atMost) (Just exactly)
        measured slot atLeast atMost =
            Counted slot (Just (Fixed atLeast)) (Just (Fixed atMost)) (Just (Fixed atLeast)) (Just (Fixed atMost)) Nothing
        inPorts comparison = ofType
            (sentence ("TRIGGER_" <> comparison <> "_SHIPS_OF_TYPE_IN_STATE") [sizeOf, kind, ("AREA", SlotField "state")])
            (sentence ("TRIGGER_" <> comparison <> "_SHIPS_IN_STATE") [sizeOf, ("AREA", SlotField "state")])
        manpower s = s { sIcons = [("manpower", "manpower")] }
        borderWar = [Field "attacker" FieldState, Field "defender" FieldState]
        sides one other = [("STATE1", SlotField one), ("STATE2", SlotField other)]
        puppet rest = ByKnown SlotScopeCountry
            (Fixed (puppetLine [("COUNTRY", SlotScopeCountry)] ("$TARGET|UY$ becomes a puppet of $COUNTRY|Y$" <> rest)))
            (Fixed (puppetLine [] ("$TARGET|UY$ becomes a puppet" <> rest)))
        puppetLine binds text = override "EFFECT_MAKE_PUPPET" (("TARGET", SlotField "target") : binds) Corrected
            { gameSays = "$TARGET|UY$ becomes a puppet of $COUNTRY|Y$.", weSay = text }
        -- A line of the game's that names the country or state the statement
        -- stands in, in the placeholder given: written as it is where one is
        -- known to stand there, and without the name where it could be any of
        -- several.
        standsIn slot placeholder key binds gameText unnamed = ByKnown slot
            (Fixed (sentence key ((placeholder, slot) : binds)))
            (Fixed (override key binds Corrected { gameSays = gameText, weSay = unnamed }))
        -- A line of the game's naming a state and a country contesting it,
        -- written with our words in place of its brackets: the country or the
        -- state the statement names, and with it the one it stands in wherever
        -- one is known to stand there.
        contested key gameText both noState noCountry = ByKnown SlotCountry
            (ByKnown SlotScopeState
                (Fixed (override key [("STATE", SlotScopeState), ("COUNTRY", SlotCountry)] (ourWords both)))
                (Fixed (override key [("COUNTRY", SlotCountry)] (ourWords noState))))
            (ByKnown SlotScopeCountry
                (Fixed (override key [("STATE", SlotState), ("COUNTRY", SlotScopeCountry)] (ourWords both)))
                (Fixed (override key [("STATE", SlotState)] (ourWords noCountry))))
            where ourWords text = Corrected { gameSays = gameText, weSay = text }
        relation = [("NAME", SlotName), ("TARGET", SlotCountry)]
        -- casualties_k in the words of casualties, counted in thousands.
        thousandCasualties key how = override key value Corrected
            { gameSays = "Has suffered " <> (if key == "CASUALTIES_GREATER_THEN" then "more" else "fewer")
                <> " than $VALUE|Y$ casualties in the current wars"
            , weSay = "Has suffered " <> how <> " $VALUE|Y$ thousand casualties in the current wars" }
        -- Locking or unlocking a tab of the faction screen, which the game
        -- names in the line.
        factionTab tab = Toggle
            (Fixed ((sentence "FACTION_ACCESS_TAB_UNLOCK" []) { sParts = [("NAME", label tab)] }))
            (Fixed ((sentence "FACTION_ACCESS_TAB_LOCK" []) { sParts = [("NAME", label tab)] }))
        hasFactionTab tab = polar
            ((sentence "TRIGGER_HAS_FACTION_TAB_UNLOCKED" []) { sParts = [("TAB", label tab)] })
            ((sentence "TRIGGER_HAS_NOT_FACTION_TAB_UNLOCKED" []) { sParts = [("TAB", label tab)] })
        -- The wiki draws a war goal as its icon.
        warGoal s = s { sIcons = [("war goal", "war goal")] }
        -- A sentence of our own, with no key of the game's behind it.
        ours text binds = (sentence "" binds) { sFix = Just Ours { weSay = text } }
        oursYesNo holds fails = polar (ours holds []) (ours fails [])
        -- A sentence of our own filling those of the slots given that its
        -- text names.
        oursFrom binds text = ours text [ (name, slot) | name <- placeholderNames text, Just slot <- [lookup name binds] ]

        effect key binds = Plain (Fixed (sentence key binds))
        label key = sentence key []
        -- A number compared in a line the game makes up of several keys: its
        -- words for the comparison, the number, and a key of the statement's
        -- own for what is compared. The game has words for each comparison
        -- denied too, so each way of comparing has its line, picked here from
        -- the key of its words and their text in the game.
        comparedIn :: ((Text, Text) -> Pick) -> Wording
        comparedIn pick = Compare
            { wMore = pick ("TRIGGER_MORE_THAN", "More than")
            , wLess = pick ("TRIGGER_LESS_THAN", "Less than")
            , wAtMost = Just (pick ("TRIGGER_AT_MOST", "At most"))
            , wAtLeast = Just (pick ("TRIGGER_AT_LEAST", "At least")) }
        -- "More than 50% Stability": the number, then what is compared.
        amountOf number what icons = comparedIn (Fixed . amountLine number what icons)
        amountLine number what icons (word, _) =
            (sentence "TRIGGER_HAS_COMPARISON_AMOUNT_TYPE" [("AMOUNT", number)])
                { sParts = [("COMPARISON", label word), ("TYPE", what)], sIcons = icons }
        -- "More than 50.00 Army Experience": the number always to two places.
        experience what icons = comparedIn $ \(word, _) -> Fixed
            ((sentence "TRIGGER_HAS_COMPARISON_VALUE2_TYPE" [("VALUE", SlotNumber)])
                { sParts = [("COMPARISON", label word), ("TYPE", label what)], sIcons = icons })
        -- "Compliance more than 50%": what is compared, then the number. The
        -- game leaves the capital on its words for the comparison there.
        valueOf number what icons = comparedIn $ \(word, text) -> Fixed
            ((sentence "TRIGGER_TYPE_COMPARISON_VALUE" [("VALUE", number)])
                { sParts =
                    [ ("TYPE", what)
                    , ("COMPARISON", override word [] Corrected { gameSays = text, weSay = T.toLower text }) ]
                , sIcons = icons })
        -- A number compared: each way's key, its text in the game, and our words
        -- for that comparison denied. The game has no words of its own for a
        -- comparison denied; ours follow its words for the comparison, and are
        -- kept with them as an override of its key so that a rewording of the
        -- one is noticed and the other looked at again.
        comparedBy placeholder icons (more, moreText, atMost) (less, lessText, atLeast) = Compare
            { wMore = Fixed (numbered more), wLess = Fixed (numbered less)
            , wAtMost = Just (Fixed (denied more moreText atMost))
            , wAtLeast = Just (Fixed (denied less lessText atLeast)) }
            where
                numbered key = (sentence key [(placeholder, SlotNumber)]) { sIcons = icons }
                denied key gameText ours = (numbered key)
                    { sFix = Just Corrected { gameSays = gameText, weSay = ours } }
        countryBy placeholder holds fails =
            polar (sentence holds [(placeholder, SlotCountry)]) (sentence fails [(placeholder, SlotCountry)])
        override key binds fix = (sentence key binds) { sFix = Just fix }
        namedBy placeholder holds fails =
            polar (sentence holds [(placeholder, SlotName)]) (sentence fails [(placeholder, SlotName)])
        amount = [("VAL", SlotNumber)]
        opinion key = sentence key [("COUNTRY", SlotCountry), ("VALUE", SlotNumber)]
        statAmount key word term = (sentence key amount) { sIcons = [(word, term)] }
        -- The game spells Marshal with two Ls.
        misspelt key gameText ours = override key [] Corrected { gameSays = gameText, weSay = ours }
        country = [("COUNTRY", SlotCountry)]
        state = [("STATE", SlotState)]
        named = [("NAME", SlotName)]
        focus = [("FOCUS", SlotFocus)]
        upgrade = [("UPGRADE", SlotName)]
        polar holds fails = Polar (Just (Fixed holds)) (Just (Fixed fails))
        flag holds fails = Prefix (Just (Fixed (sentence holds []))) (Just (Fixed (sentence fails [])))
        -- The game words an idea by the category it is filed under, or the
        -- slot an advisor fills, with a key named after each category it has
        -- words for and one for any other.
        byIdeaSlot prefix = ByIdeaSlot
            [ (T.toLower slot, sentence (prefix <> slot) idea) | slot <- ideaSlots ]
            (sentence (prefix <> "FALLBACK") idea)
        idea = [("IDEA", SlotIdea)]
        -- A country is named as itself, but a leader or anyone else is said to
        -- be of it by its adjective.
        countryOrPerson countryKey personKey = ByScope
            [ (sc, sentence personKey [("COUNTRYADJ", SlotCountryAdjective)])
            | sc <- [HOI4UnitLeader, HOI4ScopeCharacter, HOI4Operative] ]
            (Just (sentence countryKey [("NAME", SlotCountry)]))

-- | The idea categories and advisor slots the game has its own words for having
-- an idea of, as its @TRIGGER_HAS_IDEA_@ and @TRIGGER_HAS_NOT_IDEA_@ keys name
-- them. "HOI4.Settings" warns of one in use that the game has words for and this
-- leaves out.
ideaSlots :: [Text]
ideaSlots =
    [ "COUNTRY", "ECONOMY", "MOBILIZATION_LAWS", "TRADE_LAWS"
    , "POLITICAL_ADVISOR", "THEORIST", "ARMY_CHIEF", "NAVY_CHIEF", "AIR_CHIEF", "HIGH_COMMAND"
    , "TANK_MANUFACTURER", "NAVAL_MANUFACTURER", "AIRCRAFT_MANUFACTURER"
    , "MATERIEL_MANUFACTURER", "INDUSTRIAL_CONCERN"
    ]

-- | Whether a wording has words for its condition not holding, so that the
-- statement can be said the other way about under a @NOT@.
deniable :: Wording -> Bool
deniable (Polar _ (Just _)) = True
deniable (Prefix _ (Just _)) = True
deniable _ = False

-- | Words the wiki shows as an icon wherever the game's text names them, with
-- the icon's term. These are the terms pdxparse's own messages draw.
statIcons :: [(Text, Text)]
statIcons = []

-- | A sentence with nothing overridden and no words shown as icons.
sentence :: Text -> [(Text, Slot)] -> Sentence
sentence key binds = Sentence key binds [] [] Nothing

-- | An entry read the given way, whose shape is read off the words of its text.
readAs :: Reader -> Wording -> GameTextEntry
readAs reader wording = GameTextEntry reader wording Nothing

-- | An entry for a statement that has a handler of its own in "HOI4.Common".
entry :: Wording -> GameTextEntry
entry = readAs ReadHandler

-- | An entry for a statement that has a handler of its own in "HOI4.Common",
-- which fills the named slots of its wording.
entryFilling :: [Text] -> Wording -> GameTextEntry
entryFilling = readAs . ReadHandlerFilling

-- | Whether an entry leaves its reading to a handler of its own in
-- "HOI4.Common".
readsOwnWay :: Reader -> Bool
readsOwnWay ReadHandler = True
readsOwnWay (ReadHandlerFilling _) = True
readsOwnWay _ = False

-- | Every sentence a pick can come to.
pickSentences :: Pick -> [Sentence]
pickSentences (Fixed s) = [s]
pickSentences (ByScope alts other) = map snd alts ++ catMaybes [other]
pickSentences (ByIdeaSlot alts other) = map snd alts ++ [other]
pickSentences (ByTarget alts other) = map snd alts ++ [other]
pickSentences (ByNumber _ alts other) = map snd alts ++ [other]
pickSentences (ByKnown _ known other) = pickSentences known ++ pickSentences other
pickSentences (ByGiven _ given other) = pickSentences given ++ pickSentences other
pickSentences (BySign _ gain loss) = [gain, loss]
pickSentences (ByWord _ alts other) = concatMap (pickSentences . snd) alts ++ pickSentences other

-- | Every sentence a wording can come to.
wordingSentences :: Wording -> [Sentence]
wordingSentences wording = concatMap pickSentences $ case wording of
    Polar holds fails -> catMaybes [holds, fails]
    Compare more less atLeast atMost -> more : less : catMaybes [atLeast, atMost]
    Counted _ more less atLeast atMost exactly -> catMaybes [more, less, atLeast, atMost, exactly]
    Prefix holds fails -> catMaybes [holds, fails]
    Plain pick -> [pick]
    Toggle on off -> [on, off]
    Header pick -> [pick]
    Listed pick under -> pick : map snd under

-- | The text of a sentence as the game puts it together, the text of each of
-- its parts in its place, with our words wherever we override the game's.
-- 'Nothing' where one of its keys has no text in the game and we have none of
-- our own for it.
composedText :: Monad m => (Text -> m (Maybe Text)) -> Sentence -> m (Maybe Text)
composedText look s = do
    mtext <- maybe (look (sKey s)) (return . Just . weSay) (sFix s)
    foldM putIn mtext (sParts s)
    where
        putIn Nothing _ = return Nothing
        putIn (Just text) (name, part) =
            fmap (\partText -> fillPart name partText text) <$> composedText look part

-- | Put a part's text in place of each placeholder of the given name, in the
-- colour the placeholder asks for if it asks for one, as @$TYPE|H$@ does.
fillPart :: Text -> Text -> Text -> Text
fillPart name part = go
    where
        go t = case T.breakOn "$" t of
            (before, rest)
                | T.null rest -> before
                | otherwise -> case T.breakOn "$" (T.drop 1 rest) of
                    (inside, after)
                        | T.null after -> t
                        | (placeholder, format) <- T.breakOn "|" inside, placeholder == name ->
                            before <> coloured (T.drop 1 format) <> go (T.drop 1 after)
                        | otherwise -> before <> "$" <> inside <> "$" <> go (T.drop 1 after)
        coloured format = case T.find (`elem` locColourCodes) format of
            Just c -> "§" <> T.singleton c <> part <> "§!"
            Nothing -> part

-- | The placeholders a sentence fills with the handler's values, its parts'
-- included.
allBinds :: Sentence -> [(Text, Slot)]
allBinds s = sBinds s ++ concatMap (allBinds . snd) (sParts s)

-- | The words a sentence shows as icons, its parts' included.
allIcons :: Sentence -> [(Text, Text)]
allIcons s = sIcons s ++ concatMap (allIcons . snd) (sParts s)

-- | The names of the placeholders a localization's text leaves to be filled
-- in, each once, in the order they first turn up: @$COUNTRY|H$@ names
-- @COUNTRY@. A @$$@ is a dollar sign written out, and a @$@ with anything but a
-- name after it is taken for one too.
placeholderNames :: Text -> [Text]
placeholderNames = nub . go
    where
        go t = case T.breakOn "$" t of
            (_, rest)
                | T.null rest -> []
                | otherwise -> case T.breakOn "$" (T.drop 1 rest) of
                    (inside, after)
                        | T.null after -> []
                        | T.null inside -> go (T.drop 1 after)
                        | T.all isNameChar name -> name : go (T.drop 1 after)
                        | otherwise -> go after
                        where name = T.takeWhile (/= '|') inside
        isNameChar c = c `elem` ("_.-" :: String) || c `elem` ['A'..'Z'] || c `elem` ['a'..'z'] || c `elem` ['0'..'9']
