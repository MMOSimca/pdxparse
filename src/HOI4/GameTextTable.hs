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
    ,   GameTextEntry (..)
    ,   gameTextTable
    ,   ideaSlots
    ,   statIcons
    ,   sentence
    ,   entry
    ,   pickSentences
    ,   wordingSentences
    ,   placeholderNames
    ) where

import Data.List (nub)
import Data.Maybe (catMaybes)

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Data.Text as T

import MessageTools (ClauseShape (..))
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
    | SlotCharacter -- ^ A character, by name.
    | SlotParty     -- ^ An ideology, as the icon the wiki draws it with.
    | SlotDlc       -- ^ An expansion, as its icon.
    | SlotTrait     -- ^ A trait, by name.
    deriving (Eq, Show)

-- | One localization key, and how to fill it in.
data Sentence = Sentence
    {   sKey :: Text
        -- ^ The localization key.
    ,   sBinds :: [(Text, Slot)]
        -- ^ Each placeholder the key's text names, and the value that goes in
        -- it.
    ,   sIcons :: [(Text, Text)]
        -- ^ Words in the key's text the wiki shows as an icon instead, with
        -- the icon's term: where the game writes "Political Power" the wiki
        -- draws @{{icon|Political Power|1}}@.
    ,   sFix :: Maybe Override
        -- ^ Wording of our own, where the game's is wrong.
    } deriving (Show)

-- | Wording of our own for a key whose text in the game is wrong. The game's
-- text is kept as it stood when it was overridden, so that a game version that
-- changes it -- perhaps to fix it -- is noticed.
data Override = Override
    {   oGameText :: Text -- ^ The game's text, as it was overridden.
    ,   oText :: Text     -- ^ Ours, written the same way, placeholders and all.
    ,   oWhy :: Text      -- ^ What is wrong with the game's.
    } deriving (Show)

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
    deriving (Show)

-- | How the game words a statement.
data Wording
    = Polar { wHolds :: Maybe Pick, wFails :: Maybe Pick }
        -- ^ A condition, said one way when it holds and another when it does
        -- not: "Has national spirit X", "Does not have national spirit X".
    | Compare { wMore :: Pick, wLess :: Pick, wAtLeast :: Maybe Pick, wAtMost :: Maybe Pick }
        -- ^ A number compared, with one key for each way of comparing it.
    | Prefix { wHoldsPrefix :: Maybe Pick, wFailsPrefix :: Maybe Pick }
        -- ^ Text the game puts in front of a line the handler's own message
        -- writes, such as the "Not:" in front of a flag.
    | Plain Pick
        -- ^ An effect, which has no polarity.
    | Header Pick
        -- ^ The heading over a block, e.g. "Any owned state".
    deriving (Show)

-- | A statement's entry: how the game words it, and how the line reads where
-- that cannot be told from its words.
data GameTextEntry = GameTextEntry
    {   gtWording :: Wording
    ,   gtShape :: Maybe ClauseShape
    } deriving (Show)

-- | Every statement written in the game's words, keyed on its name in lower
-- case.
gameTextTable :: HashMap Text GameTextEntry
gameTextTable = HM.fromList
    [ -- Countries
      ("country_exists", entry $ polar
            (sentence "TRIGGER_COUNTRY_EXISTS" country)
            (sentence "TRIGGER_COUNTRY_DOES_NOT_EXIST" country))
    , ("original_tag", entry $ polar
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
    , ("has_war_with", entry $ polar
            (sentence "TRIGGER_HAS_WAR_WITH" country)
            (sentence "TRIGGER_HAS_NOT_WAR_WITH" country))
    , ("is_ally_with", entry $ polar
            (sentence "TRIGGER_IS_FRIEND" [("OTHER", SlotCountry)])
            (sentence "TRIGGER_IS_NOT_FRIEND" [("OTHER", SlotCountry)]))
    , ("is_in_faction_with", entry $ polar
            (sentence "TRIGGER_IS_IN_FACTION_WITH" country)
            (sentence "TRIGGER_IS_NOT_IN_FACTION_WITH" country))
    , ("is_subject_of", entry $ polar
            (sentence "TRIGGER_IS_SUBJECT_OF" [("MASTER", SlotCountry)])
            (sentence "TRIGGER_IS_NOT_SUBJECT_OF" [("MASTER", SlotCountry)]))
      -- Ideas, focuses, research and modifiers
    , ("has_idea", entry $ Polar
            (Just (byIdeaSlot "TRIGGER_HAS_IDEA_"))
            (Just (byIdeaSlot "TRIGGER_HAS_NOT_IDEA_")))
    , ("has_completed_focus", entry $ polar
            (sentence "TRIGGER_HAS_COMPLETED_FOCUS" [("FOCUS", SlotFocus)])
            (sentence "TRIGGER_HAS_NOT_COMPLETED_FOCUS" [("FOCUS", SlotFocus)]))
    , ("has_tech", entry $ polar
            (sentence "TRIGGER_HAS_TECH" [("TECH", SlotName)])
            (sentence "TRIGGER_HAS_NOT_TECH" [("TECH", SlotName)]))
    , ("has_dynamic_modifier", entry $ polar
            (sentence "TRIGGER_HAS_DYMAMIC_MODIFIER" named)
            (sentence "TRIGGER_HAS_NOT_DYMAMIC_MODIFIER" named))
      -- Characters
    , ("has_trait", entry $ polar
            (sentence "TRIGGER_HAS_TRAIT" named)
            (sentence "TRIGGER_HAS_NOT_TRAIT" named))
      -- States
    , ("state", entry $ polar
            (sentence "TRIGGER_STATE_ID" [("NAME", SlotState)])
            (sentence "TRIGGER_STATE_ID_NOT" [("NAME", SlotState)]))
    , ("owns_state", entry $ polar
            (sentence "TRIGGER_OWNS_STATE" state)
            (sentence "TRIGGER_NOT_OWNS_STATE" state))
    , ("controls_state", entry $ polar
            (sentence "TRIGGER_CONTROLS_STATE" state)
            (sentence "TRIGGER_NOT_CONTROLS_STATE" state))
    , ("is_owned_by", entry $ polar
            (sentence "TRIGGER_IS_OWNED_BY" country)
            (sentence "TRIGGER_IS_NOT_OWNED_BY" country))
    , ("is_controlled_by", entry $ polar
            (sentence "TRIGGER_IS_CONTROLLED_BY" country)
            (sentence "TRIGGER_IS_NOT_CONTROLLED_BY" country))
    , ("is_core_of", entry $ polar
            (sentence "TRIGGER_STATE_CORE_OF_COUNTRY" country)
            (sentence "TRIGGER_STATE_NOT_CORE_OF_COUNTRY" country))
      -- Flags. The game writes nothing in front of a flag that is set and
      -- "Not:" in front of one that is not, and the flag's own line follows.
    , ("has_country_flag", entry $ flag "TRIGGER_COUNTRY_FLAG_SET" "TRIGGER_COUNTRY_FLAG_NOT_SET")
    , ("has_global_flag", entry $ flag "TRIGGER_GLOBAL_FLAG_SET" "TRIGGER_GLOBAL_FLAG_NOT_SET")
    , ("has_state_flag", entry $ flag "TRIGGER_STATE_FLAG_SET" "TRIGGER_STATE_FLAG_NOT_SET")
    ]
    where
        country = [("COUNTRY", SlotCountry)]
        state = [("STATE", SlotState)]
        named = [("NAME", SlotName)]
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
sentence key binds = Sentence key binds [] Nothing

-- | An entry whose shape is read off the words of its text.
entry :: Wording -> GameTextEntry
entry wording = GameTextEntry wording Nothing

-- | Every sentence a pick can come to.
pickSentences :: Pick -> [Sentence]
pickSentences (Fixed s) = [s]
pickSentences (ByScope alts other) = map snd alts ++ catMaybes [other]
pickSentences (ByIdeaSlot alts other) = map snd alts ++ [other]
pickSentences (ByTarget alts other) = map snd alts ++ [other]

-- | Every sentence a wording can come to.
wordingSentences :: Wording -> [Sentence]
wordingSentences wording = concatMap pickSentences $ case wording of
    Polar holds fails -> catMaybes [holds, fails]
    Compare more less atLeast atMost -> more : less : catMaybes [atLeast, atMost]
    Prefix holds fails -> catMaybes [holds, fails]
    Plain pick -> [pick]
    Header pick -> [pick]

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
