{-|
Module      : HOI4.Handlers.Diplomacy
Description : Relations between countries

Handlers for opinions, war goals and declarations of war, annexation,
peace and truces, factions, relation rules, and border wars.
-}
module HOI4.Handlers.Diplomacy (
        opinion
    ,   hasOpinion
    ,   addNamedThreat
    ,   createWargoal
    ,   removeWargoal
    ,   declareWarOn
    ,   annexCountry
    ,   addToWar
    ,   diplomaticRelation
    ,   relationModifier
    ,   addRelationRuleOverride
    ) where

import Data.Foldable (fold)
import qualified Data.HashMap.Strict as HM
import Data.List (intercalate)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Control.Monad (foldM)

import Debug.Trace

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (plural, iquotes, typewriterText, colourNumSign)
import ParseWarnings (ParseWarning (..), warn)
import QQ -- everything
import SettingsTypes (LocArg (..))

import HOI4.Localization
import HOI4.GameTextTable (Slot (..))
import HOI4.Messages -- everything
import HOI4.Templates
import HOI4.Types -- everything

import HOI4.Handlers.Core (msgToPP, preMessage, preStatement, tooltipText)
import HOI4.Handlers.GameText (Comparison (..), Facts (..), facts, ownOr)
import HOI4.Handlers.Modifiers (modifierMSG)
import HOI4.Handlers.Tooltips (locKeyText)

-- Opinions

-- Add an opinion modifier towards someone (for a number of years).
data AddOpinion = AddOpinion {
        op_who :: Maybe (Either Text (Text, Text))
    ,   op_modifier :: Maybe Text
    ,   op_years :: Maybe Double
    } deriving Show

newAddOpinion :: AddOpinion
newAddOpinion = AddOpinion Nothing Nothing Nothing

-- | Handler for the effects that hand a country an opinion modifier towards
-- another, or take one away again.
--
-- An opinion modifier marked @trade@ moves how the two trade with one another
-- rather than what they think of one another, and the game says so in words of
-- its own. Which of the two an effect comes to is settled by the modifier it
-- names, not by the effect, so the modifier is looked up to tell them apart.
-- The trade wording says nothing of how long it lasts, so it is used however
-- long script asks for.
opinion :: Monad m =>
    (Text -> Text -> Text -> ScriptMessage)
        -> (Text -> Text -> Text -> Double -> ScriptMessage)
        -> (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
opinion msgIndef msgDur msgTrade stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_add_opinion (foldl' addLine newAddOpinion scr)
    where
        addLine :: AddOpinion -> GenericStatement -> AddOpinion
        addLine op [pdx| target        = $tag         |] = op { op_who = Just (Left tag) }
        addLine op [pdx| target        = $vartag:$var |] = op { op_who = Just (Right (vartag, var)) }
        addLine op [pdx| modifier      = ?label       |] = op { op_modifier = Just label }
        addLine op [pdx| years         = !n           |] = op { op_years = Just n }
        -- following two for add_mutual_opinion_modifier_effect
        addLine op [pdx| scope_country = $tag         |] = op { op_who = Just (Left tag) }
        addLine op [pdx| scope_country = $vartag:$var |] = op { op_who = Just (Right (vartag, var)) }
        addLine op [pdx| opinion_modifier = ?label    |] = op { op_modifier = Just label }
        addLine op stmt = warn (UnknownSection "opinion" stmt) op
        pp_add_opinion op = case (op_who op, op_modifier op) of
            (Just ewhom, Just modifier) -> do
                mwhomflag <- eflag (Just HOI4Country) ewhom
                mod_loc <- getGameL10n modifier
                omods <- getOpinionModifiers
                let isTrade = maybe False (fromMaybe False . omodTrade)
                                    (HM.lookup modifier omods)
                case (mwhomflag, op_years op) of
                    (Just whomflag, _) | isTrade -> return $ msgTrade modifier mod_loc whomflag
                    (Just whomflag, Nothing) -> return $ msgIndef modifier mod_loc whomflag
                    (Just whomflag, Just years) -> return $ msgDur modifier mod_loc whomflag years
                    _ -> return (preMessage stmt)
            _ -> warn (BadValue "opinion" stmt) $ return (preMessage stmt)
opinion _ _ _ stmt = preStatement stmt

data HasOpinion = HasOpinion
        {   hop_target :: Maybe Text
        ,   hop_value :: Maybe Double
        ,   hop_valuevar :: Maybe Text
        ,   hop_ltgt :: Text
        ,   hop_compare :: Comparison
        }

newHasOpinion :: HasOpinion
newHasOpinion = HasOpinion Nothing Nothing Nothing "at least" More

-- | Handler for @has_opinion@. An opinion given outright is written in the
-- game's words; one held in a variable, which the game has no words for, in
-- the message given.
hasOpinion :: forall m. Monad m =>
    (Text -> Text -> Text -> ScriptMessage) ->
    StatementHandler m
hasOpinion msg stmt@[pdx| %_ = @scr |]
    = pp_hasOpinion (foldl' addLine newHasOpinion scr)
    where
        addLine :: HasOpinion -> GenericStatement -> HasOpinion
        addLine hop [pdx| target = ?target |] = hop { hop_target = Just target }
        -- An opinion compared with @=@ is taken for a threshold wherever it
        -- stands, where any other number compared that way is taken for that
        -- number exactly outside an AI weight (see 'equalityWord'): the
        -- game's only words for an opinion are "at least" and "at most", and
        -- its own script writes ladders of them (25, 100, 150) with an @=@.
        addLine hop [pdx| value = !val |] = (atLeast hop) { hop_value = Just val }
        addLine hop [pdx| value > !val |] = (atLeast hop) { hop_value = Just val, hop_ltgt = "more than" }
        addLine hop [pdx| value < !val |] = (atMost hop) { hop_value = Just val }
        addLine hop [pdx| value = $val |] = (atLeast hop) { hop_valuevar = Just val }
        addLine hop [pdx| value > $val |] = (atLeast hop) { hop_valuevar = Just val, hop_ltgt = "more than" }
        addLine hop [pdx| value < $val |] = (atMost hop) { hop_valuevar = Just val }
        addLine hop _ = warn (UnknownSection "has_opinion" stmt) hop
        atLeast hop = hop { hop_ltgt = "at least", hop_compare = More }
        atMost hop = hop { hop_ltgt = "less than", hop_compare = Less }
        pp_hasOpinion :: HasOpinion -> PPT m Lines
        pp_hasOpinion hop = case (hop_target hop, hop_value hop, hop_valuevar hop) of
            (Just target, Just value, _) -> do
                target_flag <- flagText (Just HOI4Country) target
                let valuet = templateColor' (colourNumSign True value)
                    fc = (facts [(SlotCountry, LocWiki target_flag), (SlotNumber, LocNum value)])
                            { fcCompare = Just (hop_compare hop) }
                ownOr stmt fc (msg valuet target_flag (hop_ltgt hop))
            (Just target, _, Just valuet) -> do
                target_flag <- flagText (Just HOI4Country) target
                msgToPP (msg valuet target_flag (hop_ltgt hop))
            _ -> preStatement stmt
hasOpinion _ stmt = preStatement stmt

----------------------------------
-- Handler for add_named_threat --
----------------------------------
foldCompound "addNamedThreat" "NamedThreat" "nt"
    []
    [CompField "threat" [t|Double|] Nothing True
    ,CompField "name" [t|Text|] Nothing True
    ]
    [|  do
        threatLoc <- getGameL10n _name
        tensionLoc <- getGameL10n "WORLD_TENSION_NAME"
        return $ MsgAddNamedThreat tensionLoc _threat threatLoc
    |]

----------------------------------
-- Handler for create_wargoal --
----------------------------------

----------------------------------
-- Handler for declare_war_on --
----------------------------------

-- | What @create_wargoal@ and @declare_war_on@ both write: the wargoal type,
-- the country it is against, and the states it is over.
data WarGoal = WarGoal
    {   war_type :: Maybe Text
    ,   war_type_loc :: Maybe Text
    ,   war_target_flag :: Maybe Text
    ,   war_expire :: Maybe Double
    ,   war_generator :: Maybe (Either Text [Int]) -- ^ a variable, or the states themselves
    ,   war_states :: [Text]
    } deriving Show

parseWarGoal :: forall m. Monad m => String -> GenericScript -> PPT m WarGoal
parseWarGoal what = foldM addLine (WarGoal Nothing Nothing Nothing Nothing Nothing [])
    where
        addLine :: WarGoal -> GenericStatement -> PPT m WarGoal
        addLine wg [pdx| type = $wargoal |]
            = (\wgtype_loc -> wg
                   { war_type = Just wargoal
                   , war_type_loc = Just wgtype_loc })
              <$> getGameL10n wargoal
        addLine wg [pdx| target = $vartag:$var |]
            = (\target_loc -> wg { war_target_flag = target_loc })
              <$> eflag (Just HOI4Country) (Right (vartag, var))
        addLine wg [pdx| target = ?target |]
            = (\target_loc -> wg { war_target_flag = target_loc })
              <$> eflag (Just HOI4Country) (Left target)
        addLine wg [pdx| expire = %rhs |]
            = return wg { war_expire = floatRhs rhs }
        addLine wg stmts@[pdx| generator = %state |] = case state of
            CompoundRhs array -> do
                let states = mapMaybe stateFromArray array
                statesloc <- traverse getStateLoc states
                return wg { war_generator = Just (Right states)
                          , war_states = statesloc }
            IntRhs intstate -> do
                statesloc <- getStateLoc intstate
                return wg { war_generator = Just (Right [intstate])
                          , war_states = [statesloc] }
            GenericRhs _vartag [vstate] ->
                return wg { war_generator = Just (Left vstate) } --Need to deal with existing variables here
            GenericRhs vstate _ ->
                return wg { war_generator = Just (Left vstate) } --Need to deal with existing variables here
            _ -> warn (BadValue (T.pack (what ++ " generator")) stmts) $ return wg
        addLine wg stmt
            = warn (UnknownSection (T.pack what) stmt) $ return wg

        stateFromArray :: GenericStatement -> Maybe Int
        stateFromArray (StatementBare (IntLhs e)) = Just e
        stateFromArray stmt = warn (UnknownSection "generator array" stmt) Nothing

createWargoal :: forall m. Monad m => StatementHandler m
createWargoal stmt@[pdx| %_ = @scr |] =
    msgToPP . pp_create_wg =<< parseWarGoal "create_wargoal" scr
    where
        pp_create_wg :: WarGoal -> ScriptMessage
        pp_create_wg wg =
            let states = case war_generator wg of
                    Just (Right arr) -> T.pack $ concat [" for the ", T.unpack $ plural (length arr) "state " "states " , intercalate ", " $ map T.unpack (war_states wg)]
                    Just (Left var) -> " for the states in " <> typewriterText var
                    _ -> ""
            in case (war_type wg, war_type_loc wg,
                     war_target_flag wg,
                     war_expire wg) of
                (Nothing, _, _, _) -> preMessage stmt -- need WG type
                (_, _, Nothing, _) -> preMessage stmt -- need target
                (_, Just wgtype_loc, Just target_flag, Just days) -> MsgCreateWGDuration wgtype_loc target_flag days states
                (Just wgtype, Nothing, Just target_flag, Just days) -> MsgCreateWGDuration wgtype target_flag days states
                (_, Just wgtype_loc, Just target_flag, Nothing) -> MsgCreateWG wgtype_loc target_flag states
                (Just wgtype, Nothing, Just target_flag, Nothing) -> MsgCreateWG wgtype target_flag states
createWargoal stmt = preStatement stmt

-- | Takes away a war goal the country holds. It names the goal and whoever it
-- is held against exactly as @create_wargoal@ does.
removeWargoal :: forall m. Monad m => StatementHandler m
removeWargoal stmt@[pdx| %_ = @scr |] =
    msgToPP . pp_remove_wg =<< parseWarGoal "remove_wargoal" scr
    where
        pp_remove_wg :: WarGoal -> ScriptMessage
        pp_remove_wg wg = case (war_type wg, war_type_loc wg, war_target_flag wg) of
            (Nothing, _, _) -> preMessage stmt -- need WG type
            (_, _, Nothing) -> preMessage stmt -- need target
            (_, Just wgtype_loc, Just target_flag) -> MsgRemoveWargoal wgtype_loc target_flag
            (Just wgtype, Nothing, Just target_flag) -> MsgRemoveWargoal wgtype target_flag
removeWargoal stmt = preStatement stmt

declareWarOn :: forall m. Monad m => StatementHandler m
declareWarOn stmt@[pdx| %_ = @scr |] =
    msgToPP . pp_declare_war =<< parseWarGoal "declare_war_on" scr
    where
        pp_declare_war :: WarGoal -> ScriptMessage
        pp_declare_war wg =
            let states = case war_generator wg of
                    Just (Right arr) -> T.pack $ concat [" for the ", T.unpack $ plural (length arr) "state " "states " , intercalate ", " $ map T.unpack (war_states wg)]
                    Just (Left var) -> T.pack (" for " ++ T.unpack var)
                    _ -> ""
            in case (war_type wg, war_type_loc wg,
                     war_target_flag wg) of
                (_, _, Nothing) -> preMessage stmt -- need target
                -- Script may leave the wargoal out, declaring the war without
                -- one; there is then no kind of war to name, only the war.
                (Nothing, _, Just target_flag) -> MsgDeclareWarOnNoGoal target_flag states
                (_, Just dwtype_loc, Just target_flag) -> MsgDeclareWarOn target_flag dwtype_loc states
                (Just dwtype, Nothing, Just target_flag) -> MsgDeclareWarOn target_flag dwtype states
declareWarOn stmt = preStatement stmt

----------------------------------
-- Handler for annex_country --
----------------------------------
foldCompound "annexCountry" "AnnexCountry" "an"
    []
    [CompField "target" [t|Text|] Nothing True
    ,CompField "transfer_troops" [t|Text|] Nothing False
    ]
    [|  do
        let transferTroops = case _transfer_troops of
                Just "yes" -> " (troops transferred)"
                Just "no" -> " (troops not transferred)"
                _ -> ""
        targetTag <- flagText (Just HOI4Country) _target
        return $ MsgAnnexCountry targetTag transferTroops
    |]

----------------------------------
-- Handler for add_to_war --
----------------------------------
foldCompound "addToWar" "AddToWar" "atw"
    []
    [CompField "targeted_alliance" [t|Text|] Nothing True
    ,CompField "enemy" [t|Text|] Nothing True
    ,CompField "hostility_reason" [t|Text|] Nothing False -- guarantee, asked_to_join, war, ally
    -- Joins only the war against the named enemy instead of every war the
    -- ally is in; nothing worth writing out beyond the war already named.
    ,CompField "single_target_only" [t|Text|] Nothing False
    ]
    [|  do
        let reason = case _hostility_reason of
                Just "guarantee" -> ""
                Just "asked_to_join" -> ""
                Just "war" -> ""
                Just "ally" -> ""
                _ -> ""
        ally <- flagText (Just HOI4Country) _targeted_alliance
        enemy <- flagText (Just HOI4Country) _enemy
        return $ MsgAddToWar ally enemy reason
    |]

-------------------------------------
-- Handler for diplomatic_relation --
-------------------------------------
foldCompound "diplomaticRelation" "DiplomaticRelation" "dr"
    []
    [CompField "country" [t|Text|] Nothing True
    ,CompField "relation" [t|Text|] Nothing True
    ,CompField "active" [t|Text|] Nothing False
    ]
    [|  do
        let active = case _active of
                Just "no" -> False
                Just "yes" -> True
                _ -> True
            relation = case _relation of
                "non_aggression_pact" -> if active then "Enters a {{icon|nap|1}} with " else "Disbands the {{icon|nap|1}} with "
                "guarantee" -> if active then "Guarantee " else "Revokes guarantee for "
                "puppet" -> if active then "Becomes a subject of " else "Is no longer a subject of "
                "military_access" -> if active then "Grants military access for " else "Revokes military access for "
                "docking_rights" -> if active then "Grants docking rights for " else "Revokes docking rights for "
                _ -> "<!-- Check Script -->"
        flag <- flagText (Just HOI4Country) _country
        return $ MsgDiplomaticRelation relation flag
    |]

-----------------------------------------
-- Handler for the relation modifiers  --
-----------------------------------------

-- | Handler for @add_relation_modifier@ and the two statements that go with it.
-- An opinion modifier is only a number moving two countries towards or away from
-- each other; a relation modifier is one of the static modifiers, and what it
-- grants holds for as long as the relation between the two does, so that is
-- written out under it.
relationModifier :: forall m. Monad m =>
    (Text -> Text -> ScriptMessage) -> Bool -> StatementHandler m
relationModifier msg witheffects stmt@[pdx| %_ = @scr |] =
    case foldl' addLine (Nothing, Nothing) scr of
        (Just ewhom, Just modid) -> do
            mwhomflag <- eflag (Just HOI4Country) ewhom
            let whomflag = fromMaybe "<!-- check script -->" mwhomflag
            mmod <- HM.lookup modid <$> getModifiers
            case mmod of
                Just mod -> do
                    -- Taking the modifier away, or asking whether it is there,
                    -- says nothing new about what it grants.
                    effect <- if witheffects
                        then fold <$> traverse (modifierMSG False "") (modEffects mod)
                        else return []
                    let locName = maybe (typewriterText modid) (Doc.doc2text . iquotes) (modLocName mod)
                    return [Line (msg locName whomflag) effect]
                Nothing -> trace ("relation modifier not found: " ++ T.unpack modid) $ preStatement stmt
        _ -> warn (BadValue "relation modifier" stmt) $ preStatement stmt
    where
        addLine (whom, modid) [pdx| target = $tag |] = (Just (Left tag), modid)
        addLine (whom, modid) [pdx| target = $vartag:$var |] = (Just (Right (vartag, var)), modid)
        addLine (whom, modid) [pdx| modifier = ?label |] = (whom, Just label)
        addLine acc stmt = warn (UnknownSection "relation modifier" stmt) acc
relationModifier _ _ stmt = preStatement stmt

----------------------------------------
-- Handler for add_relation_rule_override --
----------------------------------------

-- | Handler for @add_relation_rule_override@, which lifts or imposes one of the
-- rules that would otherwise settle what two countries may do with each other.
--
-- Script may hang the override on a trigger rather than on one named country, and
-- where it does it writes out a line of its own saying when the rule applies;
-- that says it better than anything assembled from the rule names would.
addRelationRuleOverride :: forall m. Monad m => StatementHandler m
addRelationRuleOverride stmt@[pdx| %_ = @scr |] =
    case (mdesc, rules) of
        (Just desc, _) -> tooltipText MsgRelationRuleOverrideDesc =<< locKeyText HM.empty desc
        (_, rules@(_:_)) -> do
            mwhomflag <- maybe (return Nothing) (eflag (Just HOI4Country)) mtarget
            let whomflag = fromMaybe "<!-- check script -->" mwhomflag
            fold <$> traverse (msgToPP . ($ whomflag) . uncurry rule) rules
        _ -> preStatement stmt
    where
        (mtarget, mdesc, rules) = foldl' addLine (Nothing, Nothing, []) scr
        addLine (target, desc, rs) [pdx| target = $tag |] = (Just (Left tag), desc, rs)
        addLine (target, desc, rs) [pdx| target = $vartag:$var |] = (Just (Right (vartag, var)), desc, rs)
        addLine (target, desc, rs) [pdx| usage_desc = ?key |] = (target, Just key, rs)
        -- The trigger deciding when the override holds is a named block of
        -- script, and the line under @usage_desc@ is the game's own reading of it.
        addLine acc [pdx| trigger = %_ |] = acc
        addLine (target, desc, rs) [pdx| $what = %rhs |]
            | GenericRhs "yes" [] <- rhs = (target, desc, rs ++ [(what, True)])
            | GenericRhs "no" [] <- rhs = (target, desc, rs ++ [(what, False)])
        addLine acc stmt = warn (UnknownSection "add_relation_rule_override" stmt) acc

        rule "can_send_volunteers" yn = MsgRelationRuleVolunteers yn
        rule "can_access_market" yn = MsgRelationRuleMarket yn
        rule what yn = MsgRelationRuleOther what yn
addRelationRuleOverride stmt = preStatement stmt
