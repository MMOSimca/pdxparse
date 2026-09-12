{-|
Module      : HOI4.Common
Description : Message handler for Europa Hearts of Iron IV
-}
module HOI4.Common (
        ppScript
    ,   ppStatement
    ,   ppMtth
    ,   ppOne
    ,   ppMany
    ,   negationSupport
    ,   AIWillDo (..), AIModifier (..)
    ,   ppAiWillDo, ppAiMod
    ,   ppEventLoc, iquotes't
    ,   fileVars
    ,   module HOI4.Types
    ) where



import Control.Monad (when)
import Control.Monad.State (gets)

import Debug.Trace (traceM)

import Data.Char (isDigit)
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Void (Void)


import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- TODO: get rid of these, do icon key lookups from another module
import qualified Data.HashMap.Strict as HM
import Data.Trie (Trie)
import qualified Data.Trie as Tr


import Text.PrettyPrint.Leijen.Text (Doc)

import Abstract -- everything
import qualified Doc -- everything
import HOI4.Messages -- everything
import QQ (pdx)
import MessageTools (iquotes, typewriterText)
import SettingsTypes -- everything
import StatementUtils -- everything
import HOI4.Handlers -- everything
import HOI4.GameTextTable (GameTextEntry (..), Wording (Compare), deniable, gameTextTable)
import HOI4.Localization (flagText, eflag, isTag, getStateLoc, getRegionLoc, pronoun, eGetState
                         , tryLoc, tryLocAndIcon, tryLocAndIconTitle, tryLocMaybe, flagMaybeText
                         , advisorName, mioName)
import HOI4.Types -- everything

-- no particular order from here... TODO: organize this!

-- | The file-local script constants a file defines, written @\@var = 10@ at its
-- top level. Script uses them for numbers shared between the entries of one
-- file, such as the cost several decisions or focuses are all given.
fileVars :: GenericScript -> HM.HashMap Text Double
fileVars = HM.fromList . mapMaybe getvar
    where
        getvar (Statement (AtLhs var) OpEq rhs) = (,) var <$> floatRhs rhs
        getvar _ = Nothing

-- | Format a script as wiki text.
ppScript :: (HOI4Info g, Monad m) =>
    GenericScript -> PPT g m Doc
ppScript [] = return "(Nothing)"
ppScript script = imsg2doc =<< ppMany script

-- | Format a single statement as wiki text.
ppStatement :: (HOI4Info g, Monad m) =>
    GenericStatement -> PPT g m Doc
ppStatement statement = imsg2doc =<< ppIndent statement

ppIndent :: (Monad m, HOI4Info g) => GenericStatement -> PPT g m IndentedMessages
ppIndent stmt = indentUp $ ppOne stmt

-- | A flag where an (icon, text) pair is asked for: no icon, just the flag.
flagNoIcon :: (HOI4Info g, Monad m) => Text -> PPT g m (Text,Text)
flagNoIcon = fmap (mempty,) . flagText (Just HOI4Country)

-- | Extract the appropriate message(s) from a script. Statements are handled
-- one at a time, except for the runs of them that only make sense together.
ppMany :: (HOI4Info g, Monad m) => GenericScript -> PPT g m IndentedMessages
ppMany scr = do
    -- The list joins its items the way the statement heading it said it would,
    -- and a list written inside one of its items joins its own as all holding
    -- unless its own heading says otherwise.
    junction <- getPendingJunction
    withJunction junction $ withPendingJunction AllOf $
        indentUp (concat <$> (mapM ppChunk =<< chunkScript scr))

-- | Extract the appropriate message(s) from one chunk of a script.
ppChunk :: (HOI4Info g, Monad m) => ScriptChunk -> PPT g m IndentedMessages
ppChunk (PlainStmt stmt) = ppOne stmt
ppChunk (DynModChunk tts dmods isSet mods) = ppDynModChunk tts dmods isSet mods
ppChunk (IdeaSlotChunk tt ideas) = ppIdeaSlotChunk tt ideas
ppChunk (TooltipEffectChunk tt scr) = ppTooltipEffectChunk tt scr
ppChunk (StateChunk states block_pp) = do
    header <- msgToPP (MsgState states)
    return (header ++ block_pp)

-- | Write out what a block in a character's scope comes to. Script says who it
-- is about once and then everything it does to them, and where that comes to a
-- single line the two read as one sentence about the person rather than as a
-- heading with a lone item under it.
--
-- Anything longer keeps the heading, and so does a line that is not a statement
-- about the person: a @<pre>@ has to keep a line of its own to be seen, and a
-- heading of its own would be left hanging.
foldCharacter :: (HOI4Info g, Monad m) => Text -> IndentedMessages -> PPT g m IndentedMessages
foldCharacter name msgs@[(_, msg)] = do
    text <- T.strip <$> messageText msg
    -- The line stands where the heading would have, not where the message it is
    -- made from stood, which was a level further in.
    if isClause text && isThirdPerson text
        then plainMsg ("'''" <> name <> "''' " <> lowerFirst text)
        else heading name msgs
foldCharacter name msgs = heading name msgs

-- | The character's name as a heading, with what happens to them under it.
heading :: (HOI4Info g, Monad m) => Text -> IndentedMessages -> PPT g m IndentedMessages
heading name msgs = (: msgs) <$> plainMsg' (name <> ":")

-- | The number of statements in a script, counting the ones nested inside
-- compound statements as well.
scriptSize :: GenericScript -> Int
scriptSize = sum . map stmtSize
    where
        stmtSize [pdx| %_ = @scr |] = 1 + scriptSize scr
        stmtSize _ = 1

-- | Write out the body of a scripted effect or trigger in place of the name it
-- is invoked by. Script names a block once and calls it wherever it is wanted,
-- which keeps the script tidy, but it leaves a reader of the wiki holding a
-- name and nowhere to find out what it stands for.
--
-- A scripted trigger called with @= no@ asks for its conditions not to hold, as
-- one standing under a @NOT@ does, and its body is written out with them said
-- the other way about wherever that is what the call comes to. A body that is
-- not written out here leaves only the call to be read, and under a @NOT@ that
-- is denied as it stands.
ppScriptedBlock :: (HOI4Info g, Monad m) =>
    Text -> Text -> GenericStatement -> GenericStatement -> PPT g m IndentedMessages
ppScriptedBlock what name [pdx| %_ = @scr |] stmt | not (null scr) = do
    negated <- getNegated
    expanding <- getExpandedBlocks
    if name `elem` expanding then
        -- The block has come round to invoking itself, whether directly or by
        -- way of another one. Its body is already written out further up the
        -- page, so name it and leave it there.
        deniedUnderNot negated (plainStatement (what <> "(written out above) ") stmt)
    else do
        -- How large a body may be for it to be written out where it is invoked,
        -- and whether a larger one is folded away behind its name rather than
        -- left as the name alone. The script around the call is what the page is
        -- about, and a hundred lines of a helper that fifty other pages call as
        -- well would bury it, so the reader is offered the choice of unfolding
        -- it instead.
        limit <- gets (inlineScriptLimit . getSettings)
        collapse <- gets (collapseLargeScripts . getSettings)
        if scriptSize scr <= limit then do
            -- Small enough to read as part of the script around it. 'ppMany'
            -- indents what it writes, and there is nothing here for it to be
            -- indented under, so take that step back off. With no heading of
            -- its own, the body stands among the items of the list the call is
            -- written in, so where that list does not ask for all of its items
            -- to hold -- an @OR@, a count -- a body that comes to several lines
            -- is one item of it, and they stand together under a heading asking
            -- for all of them.
            junction <- getJunction
            body <- withNegated (negated /= callSaysNo stmt) $
                withExpandedBlock name (indentDown (conditionsBody scr))
            withCurrentIndent $ \i -> return $
                if junction /= AllOf && length (filter ((== i) . fst) body) > 1
                    then (i, MsgAnd) : [ (l + 1, m) | (l, m) <- body ]
                    else body
        else if not collapse then
            -- Too long, and unfolding blocks are not wanted on this wiki. The
            -- call is all there is left to say which block was passed over, so
            -- it is set as code and said to be one we chose not to write out,
            -- rather than left looking like a statement we failed to read.
            deniedUnderNot negated $ plainMsg $ "Abnormally Large " <> what <> "`"
                        <> Doc.doc2text (genericStatement2doc stmt) <> "`"
        else deniedUnderNot negated $ do
            -- Too long to read in passing. The name stays as the line the reader
            -- sees, with the body folded away behind it. It has to be written as
            -- html on the one line: a wiki list broken across the lines of a
            -- block element stops being a list. The body is the block as it is
            -- defined, whatever the call asks of it.
            body <- withNegated False $ withExpandedBlock name (ppMany scr)
            case body of
                [] -> plainStatement what stmt
                _ -> do
                    -- The body starts at whatever level the call happened to be
                    -- written at, and 'imsg2doc_html' writes a list only for
                    -- messages above level zero, so stand it on a level of its
                    -- own.
                    let base = minimum (map fst body)
                    bodyDoc <- imsg2doc_html [(i - base + 1, msg) | (i, msg) <- body]
                    plainMsg $ mconcat
                        [ what, typewriterText (Doc.doc2text (genericStatement2doc stmt)), " "
                        , "<div class=\"mw-collapsible mw-collapsed\""
                        , " data-expandtext=\"show\" data-collapsetext=\"hide\">"
                        , Doc.oneLine (Doc.doc2text bodyDoc)
                        , "</div>"
                        ]
ppScriptedBlock what _ _ stmt = do
    negated <- getNegated
    deniedUnderNot negated (plainStatement what stmt)

-- | Whether a call to a scripted block is written @= no@.
callSaysNo :: GenericStatement -> Bool
callSaysNo (Statement _ _ (GenericRhs t [])) = T.toLower t == "no"
callSaysNo _ = False

-- | What a statement's handler wrote, denied where it stands under a @NOT@.
deniedUnderNot :: (HOI4Info g, Monad m) =>
    Bool -> PPT g m IndentedMessages -> PPT g m IndentedMessages
deniedUnderNot negated action
    | negated = negationFallback =<< withNegated False action
    | otherwise = action

-- | Table of handlers for statements. Dispatch on strings is /much/ quicker
-- using a lookup table than a huge @case@ expression, which uses @('==')@ on
-- each one in turn.
--
-- When adding a new statement handler, add it to one of the sections in
-- alphabetical order if possible, and use one of the generic functions for it
-- if applicable.
ppHandlers :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
ppHandlers = foldl' Tr.unionL Tr.empty
    [ handlersRhsIrrelevant
    , handlersNumeric
    , handlersNumericCompare
    , handlersNumericIcons
    , handlersModifiers
    , handlersCompound
    , handlersLocRhs
    , handlersState
    , handlersTypewriter
    , handlersSimpleIcon
    , handlersSimpleFlag
    , handlersFlagOrYesNo
    , handlersYesNo
    , handlersTextValue
    , handlersTextAtom
    , handlersSpecialComplex
    , handlersIdeas
    , handlersMisc
    , handlersIgnored
    ]

-- | Handlers for statements where RHS is irrelevant (usually "yes")
handlersRhsIrrelevant :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersRhsIrrelevant = Tr.fromList
        [("dismantle_faction"       , rhsYesOrScope MsgDismantleFaction)
        ,("drop_cosmetic_tag"       , rhsAlwaysYes MsgDropCosmeticTag)
        ,("kill_country_leader"     , rhsAlwaysYes MsgKillCountryLeader)
        ,("leave_faction"           , rhsYesOrScope MsgLeaveFaction)
        ,("reserve_dynamic_country" , rhsAlwaysYes MsgReserveDynamicCountry)
        ,("retire"                  , rhsYesOrScope MsgRetire)
        ,("retire_country_leader"   , rhsAlwaysYes MsgRetireCountryLeader)
        ,("set_country_leader_description" , rhsIgnored MsgSetLeaderDescription)
        ,("set_faction_leader"      , rhsAlwaysYes MsgSetFactionLeader)
        ,("promote_leader"          , rhsAlwaysYes MsgPromoteToFieldMarshal)
        ,("demote_leader"           , rhsAlwaysYes MsgDemoteLeader)
        ,("remove_unit_leader_role" , rhsAlwaysYes MsgRemoveUnitLeaderRole)
        ,("set_portraits"           , rhsIgnored MsgSetPortraits)
        ,("set_country_leader_portrait" , rhsIgnored MsgSetPortraits)
        ,("set_mio_icon"            , rhsIgnored MsgSetMioIcon)
        ,("teleport_railway_guns_to_deploy_province" , rhsYesOrScope MsgTeleportRailwayGuns)
        ]

-- | Handlers for numeric statements
handlersNumeric :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersNumeric = Tr.fromList
        [("add_compliance"                   , numeric MsgAddCompliance)
        ,("add_research_slot"                , numeric MsgAddResearchSlot)
        ,("add_resistance"                   , numeric MsgAddResistance)
        ,("add_threat"                       , numeric MsgAddThreat)
        ,("reset_province_name"              , withProvince MsgResetProvinceName)
        ,("set_compliance"                   , numeric MsgSetCompliance)
        ,("set_political_power"              , numeric MsgSetPoliticalPower)
        ,("set_resistance"                   , numeric MsgSetResistance)
        ,("set_stability"                    , numeric MsgSetStability)
        ,("set_war_support"                  , numeric MsgSetWarSupport)
        ,("add_logistics"                    , numeric MsgAddLogistics)
        ,("add_planning"                     , numeric MsgAddPlanning)
        ,("add_defense"                      , numeric MsgAddDefense)
        ,("add_attack"                       , numeric MsgAddAttack)
        ,("add_coordination"                 , numeric MsgAddCoordination)
        ,("add_maneuver"                     , numeric MsgAddManeuver)
        ,("add_skill_level"                  , numeric MsgAddSkillLevel)
        ,("add_faction_initiative"           , numeric MsgAddFactionInitiative)
        ,("add_faction_influence_ratio"      , numericOrVar MsgAddFactionInfluenceRatio MsgAddFactionInfluenceRatioVar)
        ,("add_mio_research_bonus"           , numeric MsgAddMioResearchBonus)
        ,("add_mio_size"                     , numeric MsgAddMioSize)
        ,("add_mio_funds"                    , numeric MsgAddMioFunds)
        ,("add_mio_funds_gain_factor"        , numeric MsgAddMioFundsGainFactor)
        ,("add_cic"                          , numericOrVar MsgAddCic MsgAddCicVar)
        ,("controls_province"                , withProvince MsgControlsProvince)
        ,("random_select_amount"             , numeric MsgRandomSelectAmount)
        ,("add_legitimacy"                   , numericOrVar MsgAddLegitimacy MsgAddLegitimacyVar)
        ,("has_id"                           , numeric MsgHasUnitLeaderId)
        ,("has_unit_leader"                  , numeric MsgHasUnitLeaderId)
        ,("harm_operative_leader"            , numeric MsgHarmOperativeLeader)
        ,("set_equipment_fraction"           , numeric MsgSetEquipmentFraction)
        ,("add_divisional_commander_xp"      , numeric MsgAddDivisionalCommanderXp)
        ,("set_research_slots"               , numeric MsgSetResearchSlots)
        ,("set_unit_organization"            , numeric MsgSetUnitOrganization)
        ,("add_project_progress_ratio"       , numeric MsgAddProjectProgressRatio)
        ,("add_mio_design_team_assign_cost"  , numeric MsgAddMioDesignTeamAssignCost)
        ]

-- | Handlers for numeric statements that compare
handlersNumericCompare :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersNumericCompare = Tr.fromList
        [("faction_manifest_fulfillment"     , numericCompare "more than" "less than" MsgFactionManifestFulfillment MsgFactionManifestFulfillmentVar)
        ,("faction_influence_rank"           , numericCompare "lower than" "higher than" MsgFactionInfluenceRank MsgFactionInfluenceRankVar)
        ,("days_since_last_strategic_bombing" , numericCompare "more than" "fewer than" MsgDaysSinceLastStrategicBombing MsgDaysSinceLastStrategicBombingVar)
        -- A state names each of its resources as a trigger of its own.
        ,("aluminium"                        , stateResource "aluminium")
        ,("chromium"                         , stateResource "chromium")
        ,("coal"                             , stateResource "coal")
        ,("oil"                              , stateResource "oil")
        ,("rubber"                           , stateResource "rubber")
        ,("steel"                            , stateResource "steel")
        ,("tungsten"                         , stateResource "tungsten")
        ,("num_divisions"                    , numericCompare "more than" "fewer than" MsgNumDivisions MsgNumDivisionsVar)
        ,("num_of_owned_factories"           , numericCompare "more than" "fewer than" MsgNumOfOwnedFactories MsgNumOfOwnedFactoriesVar)
        ,("has_mio_size"                     , numericCompare "more than" "less than" MsgHasMioSize MsgHasMioSizeVar)
        ,("fuel_ratio"                       , numericCompare "more than" "less than" MsgFuelRatio MsgFuelRatioVar)
        ,("num_researched_technologies"      , numericCompare "more than" "fewer than" MsgNumResearchedTechnologies MsgNumResearchedTechnologiesVar)
        ,("num_tech_sharing_groups"          , numericCompare "more than" "fewer than" MsgNumTechSharingGroups MsgNumTechSharingGroupsVar)
        ,("casualties"                       , numericCompare "more than" "fewer than" MsgCasualties MsgCasualtiesVar)
        ,("casualties_k"                     , numericCompare "more than" "fewer than" MsgCasualtiesK MsgCasualtiesKVar)
        ,("unit_organization"                , numericCompare "more than" "less than" MsgUnitOrganization MsgUnitOrganizationVar)
        ,("skill"                            , numericCompare "more than" "less than" MsgSkill MsgSkillVar)
        ,("longest_war_length"               , numericCompare "more than" "less than" MsgLongestWarLength MsgLongestWarLengthVar)
        ,("has_fuel"                         , numericCompare "more than" "less than" MsgHasFuel MsgHasFuelVar)
        ,("num_occupied_states"              , numericCompare "more than" "fewer than" MsgNumOccupiedStates MsgNumOccupiedStatesVar)
        ,("manpower_per_military_factory"    , numericCompare "more than" "less than" MsgManpowerPerMilitaryFactory MsgManpowerPerMilitaryFactoryVar)
        ,("difficulty"                       , numericCompare "higher than" "lower than" MsgDifficulty MsgDifficultyVar)
        ,("alliance_strength_ratio"          , numericCompare "more than" "less than" MsgAllianceStrengthRatio MsgAllianceStrengthRatioVar)
        ,("amount_research_slots"            , numericCompare "more than" "less than" MsgAmountResearchSlots MsgAmountResearchSlotsVar)
        ,("any_war_score"                    , numericCompare "over" "under" MsgAnyWarScore MsgAnyWarScoreVar)
        ,("command_power"                    , numericCompare "more than" "less than" MsgCommandPower MsgCommandPowerVar)
        ,("compare_autonomy_progress_ratio"  , numericCompare "over" "under" MsgCompareAutonomyProgressRatio MsgCompareAutonomyProgressRatioVar)
        ,("compliance"                       , numericCompare "more than" "less than" MsgCompliance MsgComplianceVar)
        ,("resistance"                       , numericCompare "more than" "less than" MsgResistance MsgResistanceVar)
        ,("enemies_strength_ratio"           , numericCompare "over" "under" MsgEnemiesStrengthRatio MsgEnemiesStrengthRatioVar)
        ,("has_added_tension_amount"         , numericCompare "more than" "less than" MsgHasAddedTensionAmount MsgHasAddedTensionAmountVar)
        ,("has_air_experience"               , numericCompare "more than" "less than" MsgHasAirExperience MsgHasAirExperienceVar)
        ,("has_army_experience"              , numericCompare "more than" "less than" MsgHasArmyExperience MsgHasArmyExperienceVar)
        ,("has_bombing_war_support"          , numericCompare "more than" "less than" MsgHasBombingWarSupport MsgHasBombingWarSupportVar)
        ,("has_casualties_war_support"       , numericCompare "more than" "less than" MsgHasCasualtiesWarSupport MsgHasCasualtiesWarSupportVar)
        ,("has_convoys_war_support"          , numericCompare "more than" "less than" MsgHasConvoysWarSupport MsgHasConvoysWarSupportVar)
        ,("has_equipment"                    , numericCompareCompoundLoc "More than" "Less than" MsgHasEquipment MsgHasEquipmentVar)
        ,("has_navy_experience"              , numericCompare "more than" "less than" MsgHasNavyExperience MsgHasNavyExperienceVar)
        ,("has_army_manpower"                , numericCompareCompound "At least" "At most" MsgHasArmyManpower MsgHasArmyManpowerVar)
        ,("has_legitimacy"                   , numericCompare "more than" "less than" MsgHasLegitimacy MsgHasLegitimacyVar)
        ,("has_manpower"                     , numericCompare "more than" "less than" MsgHasManpower MsgHasManpowerVar)
        ,("has_political_power"              , numericCompare "more than" "less than" MsgHasPoliticalPower MsgHasPoliticalPowerVar)
        ,("political_power_daily"            , numericCompare "more than" "less than" MsgPoliticalPowerDaily MsgPoliticalPowerDailyVar)
        ,("has_stability"                    , numericCompare "more than" "less than" MsgHasStability MsgHasStabilityVar)
        ,("has_war_support"                  , numericCompare "more than" "less than" MsgHasWarSupport MsgHasWarSupportVar)
        ,("num_of_controlled_factories"      , numericCompare "more than" "fewer than" MsgNumOfControlledFactories MsgNumOfControlledFactoriesVar)
        ,("num_of_controlled_states"         , numericCompare "more than" "fewer than" MsgNumOfControlledStates MsgNumOfControlledStatesVar)
        ,("num_of_civilian_factories"        , numericCompare "More" "Fewer" MsgNumOfCivilianFactories MsgNumOfCivilianFactoriesVar)
        ,("num_of_available_civilian_factories" , numericCompare "more than" "fewer than" MsgNumOfAvailableCivilianFactories MsgNumOfAvailableCivilianFactoriesVar)
        ,("num_of_civilian_factories_available_for_projects" , numericCompare "more than" "less than" MsgNumOfProjectFactories MsgNumOfProjectFactoriesVar)
        ,("num_of_factories"                 , numericCompare "More" "Fewer" MsgNumOfFactories MsgNumOfFactoriesVar)
        ,("num_of_military_factories"        , numericCompare "More" "Fewer" MsgNumOfMilitaryFactories MsgNumOfMilitaryFactoriesVar)
        ,("num_of_nukes"                     , numericCompare "more than" "fewer than" MsgNumOfNukes MsgNumOfNukesVar)
        ,("num_of_naval_factories"           , numericCompare "More" "Fewer" MsgNumOfNavalFactories MsgNumOfNavalFactoriesVar)
        ,("num_of_operatives"                , numericCompare "more than" "fewer than" MsgNumOfOperatives MsgNumOfOperativesVar)
        ,("num_subjects"                     , numericCompare "more than" "fewer than" MsgNumSubjects MsgNumSubjectsVar)
        ,("original_research_slots"          , numericCompare "more than" "fewer than" MsgOriginalResearchSlots MsgOriginalResearchSlotsVar)
        ,("state_population"                 , numericCompare "more than" "less than" MsgStatePopulation MsgStatePopulationVar)
        ,("surrender_progress"               , numericCompare "more than" "less than" MsgSurrenderProgress MsgSurrenderProgressVar)
        ,("threat"                           , numericCompare "more than" "less than" MsgThreat MsgThreatVar)
        ,("fascism"                          , numericCompare "more than" "less than" MsgFascismCompare MsgFascismCompareVar)
        ,("democratic"                       , numericCompare "more than" "less than" MsgDemocraticCompare MsgDemocraticCompareVar)
        ,("communism"                        , numericCompare "more than" "less than" MsgCommunismCompare MsgCommunismCompareVar)
        ,("neutrality"                       , numericCompare "more than" "less than" MsgNeutralityCompare MsgNeutralityCompareVar)
        ,("num_faction_members"              , numericCompare "more than" "fewer than" MsgNumFactionMembers MsgNumFactionMembersVar)
        ,("faction_influence_ratio"          , numericCompare "more than" "less than" MsgFactionInfluenceRatio MsgFactionInfluenceRatioVar)
        ,("average_stats"                    , numericCompare "more than" "less than" MsgAverageStats MsgAverageStatsVar)
        ,("political_power_growth"           , numericCompare "more than" "less than" MsgPoliticalPowerGrowth MsgPoliticalPowerGrowthVar)
        ,("agency_upgrade_number"            , numericCompare "more than" "fewer than" MsgAgencyUpgrades MsgAgencyUpgradesVar)
        ]

-- | Handlers for numeric statements with icons
handlersNumericIcons :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersNumericIcons = Tr.fromList
        [("add_manpower"             , numericIconLoc "Manpower" "MANPOWER" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ,("add_extra_state_shared_building_slots", numericIcon "building slot" MsgAddExtraStateSharedBuildingSlots MsgAddExtraStateSharedBuildingSlotsVar)
        ,("add_political_power"      , numericIconLoc "Political Power" "POLITICAL_POWER" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ,("add_command_power"        , numericIconLoc "Command Power" "COMMAND_POWER" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ,("add_stability"            , numericIconLoc "Stability" "STABILITY" MsgGainLocPC MsgGainLoseLocIconVar)
        ,("add_war_support"          , numericIconLoc "War Support" "WAR_SUPPORT" MsgGainLocPC MsgGainLoseLocIconVar)
        ,("air_experience"           , numericIconLoc "Air Exp" "AIR_EXPERIENCE" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ,("army_experience"          , numericIconLoc "Army Exp" "ARMY_EXPERIENCE" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ,("navy_experience"          , numericIconLoc "Navy Exp" "NAVY_EXPERIENCE" MsgGainLosePosIcon MsgGainLoseLocIconVar)
        ]

-- | Handlers for statements pertaining to modifiers
handlersModifiers :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersModifiers = Tr.fromList
        [("add_dynamic_modifier"          , addDynamicModifier)
        ,("remove_dynamic_modifier"       , removeDynamicModifier)
        ,("has_dynamic_modifier"          , hasDynamicModifier)
        ,("modifier"                      , handleModifier)
        ,("add_state_modifier"            , plainmodifiermsg MsgAddStateModifier)
        ,("add_power_balance_modifier"    , addPowerBalanceModifier)
        ,("remove_power_balance_modifier" , textAtomKey "id" "modifier" MsgRemovePowerBalanceModifier tryLoc)
        ,("has_power_balance_modifier"    , textAtomKey "id" "modifier" MsgHasPowerBalanceModifier tryLoc)
        ,("research_bonus"                , handleResearchBonus)
        ,("targeted_modifier"             , handleTargetedModifier)
        ,("equipment_bonus"               , handleEquipmentBonus)
        ,("hidden_modifier"               , handleHiddenModifier)

        ,("non_shared_modifier"           , handleModifier)
        ,("corps_commander_modifier"      , handleModifier)
        ,("field_marshal_modifier"        , handleModifier)
        ,("sub_unit_modifiers"            , handleEquipmentBonus)
        ]

-- | Handlers for simple compound statements
handlersCompound :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersCompound = Tr.fromList
        -- Note that "any" can mean "all" or "one or more" depending on context.
        [        -- There is a semantic distinction between "all" and "every",
        -- namely that the former means "this is true for all <type>" while
        -- the latter means "do this for every <type>."
        -- trigger scopes
         ("all_allied_country" {- sic -}, scope HOI4Country     . compoundMessage MsgAllAlliedCountry)
        ,("all_army_leader"             , scope HOI4UnitLeader  . compoundMessage MsgAllArmyLeader)
        ,("all_character"               , scope HOI4ScopeCharacter   . compoundMessage MsgAllCharacter)
        ,("all_controlled_state"        , scope HOI4ScopeState  . compoundMessage MsgAllControlledState)
        ,("all_core_state"              , scope HOI4ScopeState  . compoundMessage MsgAllCoreState)
        ,("all_claimant"                , scope HOI4Country     . compoundMessage MsgAllClaimant)
        ,("all_country"                 , scope HOI4Country     . compoundMessage MsgAllCountry)
        ,("all_country_with_original_tag", scope HOI4Country    . compoundMessageExtractTag "original_tag_to_check" MsgAllCountryWithOriginalTag)
        ,("all_enemy_country"           , scope HOI4Country     . compoundMessage MsgAllEnemyCountry)
        ,("all_guaranteed_country"      , scope HOI4Country     . compoundMessage MsgAllGuaranteedCountry)
        ,("all_navy_leader"             , scope HOI4UnitLeader  . compoundMessage MsgAllNavyLeader)
        ,("all_neighbor_country"        , scope HOI4Country     . compoundMessage MsgAllNeighborCountry)
        ,("all_neighbor_state"          , scope HOI4ScopeState  . compoundMessage MsgAllNeighborState)
        ,("all_occupied_country"        , scope HOI4Country     . compoundMessage MsgAllOccupiedCountry)
        ,("all_operative_leader"        , scope HOI4Operative   . compoundMessage MsgAllOperativeLeader)
        ,("all_other_country"           , scope HOI4Country     . compoundMessage MsgAllOtherCountry)
        ,("all_owned_state"             , scope HOI4ScopeState  . compoundMessage MsgAllOwnedState)
        ,("all_state"                   , scope HOI4ScopeState  . compoundMessage MsgAllState)
        ,("all_subject_countries"{- sic -}, scope HOI4Country    . compoundMessage MsgAllSubjectCountries)
        ,("all_unit_leader"             , scope HOI4UnitLeader  . compoundMessage MsgAllUnitLeader)
        ,("any_allied_country"          , scope HOI4Country     . compoundMessageScope MsgAnyAlliedCountry)
        ,("any_army_leader"             , scope HOI4UnitLeader  . compoundMessageScope MsgAnyArmyLeader)
        ,("any_character"               , scope HOI4ScopeCharacter   . compoundMessageScope MsgAnyCharacter)
        ,("any_controlled_state"        , scope HOI4ScopeState  . compoundMessageScope MsgAnyControlledState)
        ,("any_core_state"              , scope HOI4ScopeState  . compoundMessageScope MsgAnyCoreState)
        ,("any_country"                 , scope HOI4Country     . compoundMessageScope MsgAnyCountry)
        ,("any_country_division"        , scope HOI4Division     . compoundMessageScope MsgAnyCountryDivision)
        ,("any_country_with_core"       , scope HOI4Country     . compoundMessageScope MsgAnyCountryWithCore)
        ,("any_country_with_original_tag", scope HOI4Country    . compoundMessageExtractTag "original_tag_to_check" MsgAnyCountryWithOriginalTag)
        ,("any_enemy_country"           , scope HOI4Country     . compoundMessageScope MsgAnyEnemyCountry)
        ,("any_guaranteed_country"      , scope HOI4Country     . compoundMessageScope MsgAnyGuaranteedCountry)
        ,("any_home_area_neighbor_country", scope HOI4Country    . compoundMessageScope MsgAnyHomeAreaNeighborCountry)
        ,("any_navy_leader"             , scope HOI4UnitLeader  . compoundMessageScope MsgAnyNavyLeader)
        ,("any_neighbor_country"        , scope HOI4Country     . compoundMessageScope MsgAnyNeighborCountry)
        ,("any_neighbor_state"          , scope HOI4ScopeState  . compoundMessageScope MsgAnyNeighborState)
        ,("any_occupied_country"        , scope HOI4Country     . compoundMessageScope MsgAnyOccupiedCountry)
        ,("any_operative_leader"        , scope HOI4Operative   . compoundMessageScope MsgAnyOperativeLeader)
        ,("any_other_country"           , scope HOI4Country     . compoundMessageScope MsgAnyOtherCountry)
        ,("any_other_country_with_original_tag_of" , scope HOI4Country . compoundMessageExtract "target" MsgAnyOtherCountryWithOriginalTagOf)
        ,("any_country_with_original_tag_of" , scope HOI4Country . compoundMessageExtract "target" MsgAnyCountryWithOriginalTagOf)
        ,("all_country_with_original_tag_of" , scope HOI4Country . compoundMessageExtract "target" MsgAllCountryWithOriginalTagOf)
        ,("every_country_with_original_tag_of" , scope HOI4Country . compoundMessageExtract "target" MsgEveryCountryWithOriginalTagOf)
        ,("any_owned_state"             , scope HOI4ScopeState  . compoundMessageScope MsgAnyOwnedState)
        ,("any_state"                   , scope HOI4ScopeState  . compoundMessageScope MsgAnyState)
        ,("any_state_in"                , scope HOI4ScopeState  . anyStateIn)
        ,("any_state_of"                , scope HOI4ScopeState  . listedScope MsgAnyStateOf listedState)
        ,("all_state_of"                , scope HOI4ScopeState  . listedScope MsgAllStateOf listedState)
        ,("any_country_of"              , scope HOI4Country     . listedScope MsgAnyCountryOf (flagText (Just HOI4Country)))
        ,("all_country_of"              , scope HOI4Country     . listedScope MsgAllCountryOf (flagText (Just HOI4Country)))
        ,("any_state_division"          , scope HOI4Division    . compoundMessageScope MsgAnyStateDivision)
        ,("any_subject_country"         , scope HOI4Country     . compoundMessageScope MsgAnySubjectCountry)
        ,("any_unit_leader"             , scope HOI4UnitLeader  . compoundMessageScope MsgAnyUnitLeader)
        -- effect scopes
        ,("every_army_leader"           , scope HOI4UnitLeader  . compoundMessageScope MsgEveryArmyLeader)
        ,("every_character"             , scope HOI4ScopeCharacter   . compoundMessageScope MsgEveryCharacter)
        ,("every_controlled_state"      , scope HOI4ScopeState  . compoundMessageScope MsgEveryControlledState)
        ,("every_core_state"            , scope HOI4ScopeState  . compoundMessageScope MsgEveryCoreState)
        ,("every_country"               , scope HOI4Country     . compoundMessageScope MsgEveryCountry)
        ,("every_country_division"      , scope HOI4Division     . compoundMessageScope MsgEveryCountryDivision)
        ,("every_country_with_original_tag", scope HOI4Country  . compoundMessageExtractTag "original_tag_to_check" MsgEveryCountryWithOriginalTag)
        ,("every_allied_country"         , scope HOI4Country     . compoundMessageScope MsgEveryAlliedCountry)
        ,("every_enemy_country"         , scope HOI4Country     . compoundMessageScope MsgEveryEnemyCountry)
        ,("every_faction_member"        , scope HOI4Country     . compoundMessageScope MsgEveryFactionMember)
        ,("every_navy_leader"           , scope HOI4UnitLeader  . compoundMessageScope MsgEveryNavyLeader)
        ,("every_military_industrial_organization" , compoundMessageScope MsgEveryMio)
        -- A limit narrows what any_ picks among, so it can read on from the
        -- heading; all_ asks it of every one, so its limit stays a list.
        ,("all_military_industrial_organization" , compoundMessage MsgAllMio)
        ,("any_military_industrial_organization" , compoundMessageScope MsgAnyMio)
        ,("random_military_industrial_organization" , compoundMessageScope MsgRandomMio)
        ,("every_neighbor_country"      , scope HOI4Country     . compoundMessageScope MsgEveryNeighborCountry)
        ,("every_neighbor_state"        , scope HOI4ScopeState  . compoundMessageScope MsgEveryNeighborState)
        ,("every_occupied_country"      , scope HOI4Country     . compoundMessageScope MsgEveryOccupiedCountry)
        ,("every_operative"             , scope HOI4Operative   . compoundMessageScope MsgEveryOperative)
        ,("every_other_country"         , scope HOI4Country     . compoundMessageScope MsgEveryOtherCountry)
        ,("every_owned_state"           , scope HOI4ScopeState  . compoundMessageScope MsgEveryOwnedState)
        ,("every_possible_country"      , scope HOI4Country     . compoundMessageScope MsgEveryPossibleCountry)
        ,("every_state"                 , scope HOI4ScopeState  . compoundMessageScope MsgEveryState)
        ,("every_state_division"        , scope HOI4Division     . compoundMessageScope MsgEveryStateDivision)
        ,("every_subject_country"       , scope HOI4Country     . compoundMessageScope MsgEverySubjectCountry)
        ,("every_unit_leader"           , scope HOI4UnitLeader  . compoundMessageScope MsgEveryUnitLeader)
        ,("global_every_army_leader"    , scope HOI4UnitLeader  . compoundMessageScope MsgGlobalEveryArmyLeader)
        ,("random_army_leader"          , scope HOI4UnitLeader  . compoundMessageScope MsgRandomArmyLeader)
        ,("random_character"            , scope HOI4ScopeCharacter   . compoundMessageScope MsgRandomCharacter)
        ,("random_scientist"            , scope HOI4ScopeCharacter   . compoundMessageScope MsgRandomScientist)
        ,("random_controlled_state"     , scope HOI4ScopeState  . compoundMessageScope MsgRandomControlledState)
        ,("random_core_state"           , scope HOI4ScopeState  . compoundMessageScope MsgRandomCoreState)
        ,("random_country"              , scope HOI4Country     . compoundMessageScope MsgRandomCountry)
        ,("random_country_division"     , scope HOI4Division    . compoundMessageScope MsgRandomCountryDivision)
        ,("random_country_with_original_tag", scope HOI4Country . compoundMessageExtractTag "original_tag_to_check" MsgRandomCountryWithOriginalTag)
        ,("random_enemy_country"        , scope HOI4Country     . compoundMessageScope MsgRandomEnemyCountry)
        ,("random_navy_leader"          , scope HOI4UnitLeader  . compoundMessageScope MsgRandomNavyLeader)
        ,("random_neighbor_country"     , scope HOI4Country     . compoundMessageScope MsgRandomNeighborCountry)
        ,("random_neighbor_state"       , scope HOI4ScopeState  . compoundMessageScope MsgRandomNeighborState)
        ,("random_occupied_country"     , scope HOI4Country     . compoundMessageScope MsgRandomOccupiedCountry)
        ,("random_operative"            , scope HOI4Operative   . compoundMessageScope MsgRandomOperative)
        ,("random_other_country"        , scope HOI4Country     . compoundMessageScope MsgRandomOtherCountry)
        ,("random_owned_controlled_state" , scope HOI4ScopeState . compoundMessageScope MsgRandomOwnedControlledState)
        ,("random_owned_state"          , scope HOI4ScopeState  . compoundMessageScope MsgRandomOwnedState)
        ,("random_state"                , scope HOI4ScopeState  . compoundMessageScope MsgRandomState)
        ,("random_state_division"       , scope HOI4Division    . compoundMessageScope MsgRandomStateDivision)
        ,("random_subject_country"      , scope HOI4Country     . compoundMessageScope MsgRandomSubjectCountry)
        ,("random_unit_leader"          , scope HOI4UnitLeader  . compoundMessageScope MsgRandomUnitLeader)
        -- dual scopes
        ,("root"                        , compoundMessagePronoun) --ROOT
        ,("prev"                        , compoundMessagePronoun) --PREV
        ,("prev.prev"                   , compoundMessagePronoun) -- need beter way
        ,("prev.prev.prev"              , compoundMessagePronoun) -- need beter way
        ,("from"                        , compoundMessagePronoun) --FROM
        ,("from.from"                   , compoundMessagePronoun) -- need beter way
        ,("from.from.from"              , compoundMessagePronoun) -- need beter way
        ,("this"                       , thisScope) --THIS
        ,("overlord"                    , scope HOI4Country   . compoundMessageScope MsgOverlordSCOPE)
        ,("root.overlord"               , scope HOI4Country   . compoundMessageScope MsgROOTOverlordSCOPE)
        ,("faction_leader"              , scope HOI4Country   . compoundMessageScope MsgFactionLeaderSCOPE)
        ,("owner"                       , compoundMessagePronoun)
        ,("controller"                  , scope HOI4Country   . compoundMessageScope MsgControllerSCOPE)
        ,("capital_scope"               , scope HOI4ScopeState  . compoundMessageScope MsgCapitalSCOPE)
        ,("event_target"                , compoundMessageTagged MsgSCOPEEventTarget (Just HOI4Misc)) -- Tagged blocks
        ,("var"                         , compoundMessageTagged MsgSCOPEVariable (Just HOI4Misc)) -- Tagged blocks
        -- arrays
        ,("all_of_scopes"               , scope HOI4Misc . compoundMessageExtract "array" MsgAllOfScopes)
        ,("any_of_scopes"               , scope HOI4Misc . compoundMessageExtract "array" MsgAnyOfScopes)
        ,("any_of"                      , arrayLoop MsgAnyOf)
        ,("all_of"                      , arrayLoop MsgAllOf)
        ,("for_each_loop"               , arrayLoop MsgForEachLoop)
        ,("for_each_scope_loop"         , scope HOI4Misc . compoundMessageExtract "array" MsgForEachScopeLoop)
        ,("random_scope_in_array"       , scope HOI4Misc . compoundMessageExtract "array" MsgRandomScopeInArray)
        -- flow control
        ,("and"                         , compoundMessageAnd) --AND
        ,("not"                         , compoundMessageNot) --NOT
        ,("or"                          , compoundMessageOr) --OR
        ,("count_triggers"              , countTriggers)
        ,("hidden_trigger"              , compoundMessage MsgHiddenTriggers)
        ,("custom_trigger_tooltip"      , customTriggerTooltip)
        ,("hidden_effect"               , compoundMessage MsgHiddenEffect)        ,("else"                    ,                      compoundMessage MsgElse)
        ,("else_if"                     , compoundMessageCondition MsgElseIf)
        ,("if"                          , compoundMessageCondition MsgIf)
        ,("limit"                       , setIsInEffect False . compoundMessage MsgLimit) -- often needs editing
        ,("prioritize"                  , prioritize) -- often needs editing
        ,("while_loop_effect"           , compoundMessage MsgWhile) -- always needs editing
        ,("for_loop_effect"             , forLoopEffect)
        -- random and random_list are also part of flow control but are more complicated

        -- What follows is done to the country made up here, not to the one the
        -- script was about.
        ,("create_dynamic_country"  , scope HOI4Country . compoundMessageExtractTag "original_tag" MsgCreateDynamicCountry)

        -- What follows is done to the special project named after the "sp:",
        -- not to the country or state the script was scoped to.
        ,("sp"                          , specialProjectScope)
        ]

-- | Handlers for simple statements where RHS is a localizable atom
handlersLocRhs :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersLocRhs = Tr.fromList
        [("create_faction"        , withLocAtom MsgCreateFaction)
        ,("set_state_name"        , withLocAtom MsgSetStateName)
        ,("set_state_category"    , withLocAtom MsgSetStateCategory)
        ,("has_country_leader_with_trait" , withLocAtom MsgHasCountryLeaderWithTrait)
        ,("has_decision"          , withLocAtomKey MsgHasDecision)
        ,("has_power_balance"     , withLocAtomCompound MsgHasPowerBalance)
        ,("has_tech"              , withLocAtom MsgHasTech)
        ,("has_template"          , withLocAtom MsgHasTemplate)
        ,("occupation_law"        , withLocAtom MsgOccupationLaw)
        ,("is_character"          , withLocAtom MsgIsCharacter)
        ,("is_on_continent"       , withLocAtom MsgIsOnContinent)
        ,("is_in_tech_sharing_group" , withLocAtomName MsgIsInTechSharingGroup)
        ,("has_template_containing_unit" , withLocAtom MsgHasTemplateContainingUnit)
        ,("has_template_majority_unit" , withLocAtom MsgHasTemplateMajorityUnit)
        ,("division_has_battalion_in_template" , withLocAtom MsgDivisionHasBattalionInTemplate)
        ,("has_completed_faction_goal" , withLocAtom MsgHasCompletedFactionGoal)
        ,("has_mio_trait"         , withLocAtom MsgHasMioTrait)
        ,("remove_ideas_with_trait" , withLocAtom MsgRemoveIdeasWithTrait)
        ,("remove_from_tech_sharing_group" , withLocAtomName MsgRemoveFromTechSharingGroup)
        ,("add_to_tech_sharing_group" , withLocAtomName MsgAddToTechSharingGroup)
        ,("remove_power_balance"  , withLocAtomCompound MsgRemovePowerBalance)
        ,("has_idea_with_trait"   , withLocAtom MsgHasIdeaWithTrait)
        ,("has_state_category"    , withLocAtom MsgHasStateCategory)
        ,("has_country_leader_ideology" , withLocAtom MsgHasCountryLeaderIdeology)
        -- The rules are localized under their name in capitals, the same way
        -- 'HOI4.Handlers.Politics.setRule' looks them up.
        ,("has_rule"              , withLocAtom' MsgHasCountryRule T.toUpper)
        ,("is_researching_technology" , withLocAtom MsgIsResearchingTechnology)
        ,("set_faction_name"      , withLocAtom MsgSetFactionName)
        ,("retire_ideology_leader" , withLocAtom MsgRetireIdeologyLeader)
        ,("kill_ideology_leader"  , withLocAtom MsgKillIdeologyLeader)
        ,("has_ideology"          , withLocAtom MsgHasIdeology)
        ,("has_trait"             , withLocAtom MsgHasTrait)
        ,("activate_mission_tooltip" , withLocAtom MsgActivateMissionTooltip)
        -- The project is named with a @sp:@ in front of it, which is not part of
        -- the key its name is localized under.
        ,("is_special_project_completed" , withLocAtom' MsgIsSpecialProjectCompleted stripProjectPrefix)
        ,("is_special_project_being_researched" , withLocAtom' MsgIsSpecialProjectBeingResearched stripProjectPrefix)
        ,("is_character_slot"     , withLocAtom MsgIsCharacterSlot)
        -- @is_character_slot@ is the game's own alias for this one.
        ,("has_advisor_role"      , withLocAtom MsgIsCharacterSlot)
        ,("set_grand_doctrine"    , withLocAtom MsgSetGrandDoctrine)
        ,("division_has_majority_template" , withLocAtom MsgDivisionHasMajorityTemplate)
        ,("set_mio_name_key"      , withLocAtom MsgSetMioNameKey)
        ,("has_ideology_group"    , withLocAtom MsgHasIdeologyGroup)
        ,("has_facility_specialization" , withLocAtom MsgHasFacilitySpecialization)
        ,("has_design_based_on"   , withLocAtom MsgHasDesignBasedOn)
        ,("set_occupation_law"    , withLocAtom MsgSetOccupationLaw)
        ,("set_sub_doctrine"      , withLocAtom MsgSetSubDoctrine)
        ,("has_subdoctrine_in_track" , withLocAtom MsgHasSubdoctrineInTrack)
        ,("set_faction_rule"      , withLocAtom MsgSetFactionRule)
        ,("add_faction_goal"      , withLocAtom MsgAddFactionGoal)
        ,("set_faction_manifest"  , withLocAtom MsgSetFactionManifest)
        ,("set_occupation_law_where_available" , withLocAtom MsgSetOccupationLawWhereAvailable)
        -- The tactic is named by a localization key of its own, kept apart from
        -- the rest in tactics_l_english.yml.
        ,("unlock_tactic"         , withLocAtom MsgUnlockTactic)
        ,("unlock_decision_category_tooltip" , withLocAtom MsgUnlockDecisionCategoryTooltip)
        ,("tooltip"               , tooltipWith MsgTooltip)
        ,("custom_effect_tooltip" , tooltipWith MsgCustomEffectTooltip)
        ]

-- | Handlers for statements whose RHS is a state ID
handlersState :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersState = Tr.fromList
        [("add_state_claim"      , withState MsgAddStateClaim)
        ,("is_on_same_continent_as" , withState MsgIsOnSameContinentAs)
        ,("add_state_core"       , withState MsgAddStateCore)
        ,("controls_state"       , withState MsgControlsState)
        ,("has_full_control_of_state" , withState MsgHasFullControlOfState)
        ,("owns_state"           , withState MsgOwnsState)
        ,("remove_state_claim"   , withState MsgRemoveStateClaim)
        ,("remove_state_core"    , withState MsgRemoveStateCore)
        ,("set_state_controller" , withState MsgSetStateController)
        ,("set_state_owner"      , withState MsgSetStateOwner)
        ,("state"                , withState MsgStateId)
        ,("remove_resource_rights" , withState MsgRemoveResourceRights)
        ,("transfer_state"       , withState MsgTransferState)
        ]

-- | Simple statements whose RHS should be presented as is, in typewriter face
--   or just need the RHS unmodified
handlersTypewriter :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersTypewriter = Tr.fromList
        [("clr_character_flag"   , withMaybelocAtom2 MsgCharacterFlag MsgClearFlag)
        ,("clr_country_flag"     , withMaybelocAtom2 MsgCountryFlag MsgClearFlag)
        ,("clr_global_flag"      , withMaybelocAtom2 MsgGlobalFlag MsgClearFlag)
        ,("clr_state_flag"       , withMaybelocAtom2 MsgStateFlag MsgClearFlag)
        ,("clr_unit_leader_flag" , withMaybelocAtom2 MsgUnitLeaderFlag MsgClearFlag)
        ,("has_focus_tree"       , withNonlocAtom MsgHasFocusTree)
        ,("save_event_target_as" , withNonlocAtom MsgSaveEventTargetAs)
        ,("save_global_event_target_as", withNonlocAtom MsgSaveGlobalEventTargetAs)
        ,("set_cosmetic_tag"     , withNonlocAtom MsgSetCosmeticTag)
        ,("has_cosmetic_tag"     , withNonlocAtom MsgHasCosmeticTag)

        ,("load_oob"             , withNonlocAtom MsgLoadOob)
        ,("has_event_target"     , withNonlocAtom MsgHasEventTarget)
        ,("clear_global_event_target" , withNonlocAtom MsgClearGlobalEventTarget)
        ,("clear_array"          , withNonlocAtom MsgClearArray)
        ,("clear_temp_array"     , withNonlocAtom MsgClearTempArray)
        ,("has_faction_template" , withNonlocAtom MsgHasFactionTemplate)
        ,("has_opinion_modifier" , withNonlocAtom MsgHasOpinionMod)

        ,("round_variable"       , withNonlocAtom MsgRoundVariable)
        ,("round_temp_variable"  , withNonlocAtom MsgRoundTempVariable)
        ,("clear_variable"       , withNonlocAtom MsgClearVariable)
        ,("has_variable"         , withNonlocAtom MsgHasVariable)
        ]

-- | Handlers for simple statements with icon
handlersSimpleIcon :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersSimpleIcon = Tr.fromList
        [("can_construct_building"  , withLocAtomIcon MsgCanConstructBuilding False)
        ,("has_autonomy_state"      , withLocAtomIcon MsgHasAutonomyState True)
        ,("has_government"          , withPartyIcon MsgHasGovernment)
        ,("set_country_leader_ideology" , withPartyIcon MsgSetCountryLeaderIdeology)
        ]

-- | Handlers for simple statements with a flag or pronoun
handlersSimpleFlag :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersSimpleFlag = Tr.fromList
        [("add_claim_by"            , withFlag MsgAddClaimBy)
        ,("add_core_of"             , withFlag MsgAddCoreOf)
        ,("add_nationality"         , withFlag MsgAddNationality)
        ,("add_to_faction"          , withFlag MsgAddToFaction)
        ,("change_tag_from"         , withFlag MsgChangeTagFrom)
        ,("country_exists"          , withFlag MsgCountryExists)
        ,("has_defensive_war_with"  , withFlag MsgHasDefensiveWarWith)
        ,("give_guarantee"          , withFlag MsgGiveGuarantee)
        ,("give_military_access"    , withFlag MsgGiveMilitaryAccess)
        ,("has_attache_from"        , withFlag MsgHasAttacheFrom)
        ,("has_border_war_with"     , withFlag MsgHasBorderWarWith)
        ,("has_guaranteed"          , withFlag MsgHasGuaranteed)
        ,("has_military_access_to" , withFlag MsgHasMilitaryAccessTo)
        ,("gives_military_access_to" , withFlag MsgGivesMilitaryAccessTo)
        ,("has_non_aggression_pact_with" , withFlag MsgHasNonAggressionPactWith)
        ,("has_offensive_war_with"  , withFlag MsgHasOffensiveWarWith)
        ,("has_subject"             , withFlag MsgHasSubject)
        ,("occupied_country_tag"    , withFlag MsgOccupiedCountryTag)
        ,("inherit_technology"      , withFlag MsgInheritTechnology)
        ,("is_ally_with"            , withFlag MsgIsAllyWith)
        ,("is_controlled_by"        , withFlag MsgIsControlledBy)
        ,("is_exiled_in"            , withFlag MsgIsExiledIn)
        ,("is_fully_controlled_by"  , withFlag MsgIsFullyControlledBy)
        ,("is_guaranteed_by"        , withFlag MsgIsGuaranteedBy)
        ,("is_hosting_exile"        , withFlag MsgIsHostingExile)
        ,("is_in_faction_with"      , withFlag MsgIsInFactionWith)
        ,("is_justifying_wargoal_against" , withFlag MsgIsJustifyingWargoalAgainst)
        ,("is_neighbor_of"          , withFlag MsgIsNeighborOf)
        ,("is_owned_and_controlled_by" , withFlag MsgIsOwnedAndControlledBy)
        ,("is_puppet_of"            , withFlag MsgIsPuppetOf)
        ,("is_claimed_by"           , withFlag MsgIsClaimedBy)
        ,("is_core_of"              , withFlag MsgIsStateCore)
        ,("is_subject_of"           , withFlag MsgIsSubjectOf)
        ,("is_owned_by"             , withFlag MsgIsOwnedBy)
        ,("recall_volunteers_from"  , withFlag MsgRecallVolunteersFrom)
        ,("release"                 , withFlag MsgRelease)
        ,("release_puppet"          , withFlag MsgReleasePuppet)
        ,("release_puppet_on_controlled" , withFlag MsgReleasePuppet)
        ,("remove_claim_by"         , withFlag MsgRemoveClaimBy)
        ,("remove_core_of"          , withFlag MsgRemoveCoreOf)
        ,("remove_from_faction"     , withFlag MsgRemoveFromFaction)
        ,("set_state_controller_to" , withFlag MsgSetStateControllerTo)
        ,("tag"                     , withFlag MsgCountryIs)
        ,("transfer_state_to"       , withFlag MsgTransferStateTo)
        ,("has_war_with"            , withFlag MsgHasWarWith)
        ,("has_war_together_with"   , withFlag MsgHasWarTogetherWith)
        ,("release_on_controlled"   , withFlag MsgReleaseOnControlled)
        ,("end_puppet"              , withFlag MsgEndPuppet)
        ,("send_embargo"            , withFlag MsgSendEmbargo)
        ,("is_embargoed_by"         , withFlag MsgIsEmbargoedBy)
        ,("is_embargoing"           , withFlag MsgIsEmbargoing)
        ,("has_market_access_with"  , withFlag MsgHasMarketAccessWith)
        ,("give_market_access"      , withFlag MsgGiveMarketAccess)
        ,("has_annex_war_goal"      , withFlag MsgHasAnnexWarGoal)
        ,("has_truce_with"          , withFlag MsgHasTruceWith)
        ,("recall_attache"          , withFlag MsgRecallAttache)
        ,("hold_election"           , withFlag MsgHoldElection)
        ,("end_exile"               , withFlag MsgEndExile)
        ,("copy_tag"                , withFlag MsgCopyTag)
        ,("can_declare_war_on"      , withFlag MsgCanDeclareWarOn)
        ,("capture_by"              , withFlag MsgCaptureBy)
        ,("captured_by"             , withFlag MsgCapturedBy)
        ,("civilwar_target"         , withFlag MsgCivilwarTarget)
        ,("is_lend_leasing"         , withFlag MsgIsLendLeasing)
        ,("break_embargo"           , withFlag MsgBreakEmbargo)
        ,("add_civil_war_target"    , withFlag MsgAddCivilWarTarget)
        ,("set_state_owner_to"      , withFlag MsgSetStateOwnerTo)
        ,("original_tag"            , withFlag MsgOriginalTag)
        ]

-- | Handlers for simple generic statements with a flag or "yes"/"no"
handlersFlagOrYesNo :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersFlagOrYesNo = Tr.fromList
        [("start_resistance"            , withFlagOrBool MsgStartResistance MsgCountryStartResistance)
        ]

-- | Handlers for yes/no statements
handlersYesNo :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersYesNo = Tr.fromList
        [("is_ai"                       , withBool MsgIsAIControlled)
        ,("advisor_can_be_fired"        , withBool MsgAdvisorCanBeFired)
        ,("is_advisor"                  , withBool MsgIsAdvisor)
        ,("is_army_leader"              , withBool MsgIsArmyLeader)
        ,("is_navy_leader"              , withBool MsgIsNavyLeader)
        ,("is_leading_army"             , withBool MsgIsLeadingArmy)
        ,("is_political_advisor"        , withBool MsgIsPoliticalAdvisor)
        ,("is_assigned"                 , withBool MsgIsAssigned)
        ,("has_active_resistance"       , withBool MsgHasActiveResistance)
        ,("is_dynamic_country"          , withBool MsgIsDynamicCountry)
        ,("is_border_conflict"          , withBool MsgIsBorderConflict)
        ,("is_army_chief"               , withBool MsgIsArmyChief)
        ,("is_air_chief"                , withBool MsgIsAirChief)
        ,("is_tutorial"                 , withBool MsgIsTutorial)
        ,("is_general_captured"         , withBool MsgIsGeneralCaptured)
        ,("is_ironman"                  , withBool MsgIsIronman)
        ,("is_operative"                , withBool MsgIsOperative)
        ,("is_mio_available"            , withBool MsgIsMioAvailable)
        ,("set_faction_military_unlocked" , withBool MsgSetFactionMilitaryUnlocked)
        ,("is_locked"                   , withBool MsgIsTemplateLocked)
        ,("has_army_ledger"             , withBool MsgHasArmyLedger)
        ,("has_navy_ledger"             , withBool MsgHasNavyLedger)
        ,("has_air_ledger"              , withBool MsgHasAirLedger)
        ,("is_hired_as_advisor"         , withBool MsgIsHiredAsAdvisor)
        ,("always"                      , withBool MsgAlways)
        ,("exists"                      , withBool MsgExists)
        ,("has_attache"                 , withBool MsgHasAttache)
        ,("has_border_war"              , withBool MsgHasBorderWar)
        ,("has_capitulated"             , withBool MsgHasCapitulated)
        ,("has_civil_war"               , withBool MsgHasCivilWar)
        ,("has_defensive_war"           , withBool MsgHasDefensiveWar)
        ,("has_intelligence_agency"     , withBool MsgHasIntelligenceAgency)
        ,("is_field_marshal"            , withBool MsgIsFieldMarshal)
        ,("is_corps_commander"          , withBool MsgIsCorpsCommander)
        ,("has_done_agency_upgrade"     , withLookupAtom agencyUpgradeLink MsgHasDoneAgencyUpgrade)
        ,("create_intelligence_agency"  , createIntelligenceAgency)
        ,("upgrade_intelligence_agency" , withLookupAtom agencyUpgradeLink MsgUpgradeIntelligenceAgency)
        ,("has_offensive_war"           , withBool MsgHasOffensiveWar)
        ,("has_war"                     , withBool MsgHasWar)
        ,("has_war_with_major"          , withBool MsgHasWarWithMajor)
        ,("is_capital"                  , withBool MsgIsCapital)
        ,("is_coastal"                  , withBool MsgIsCoastal)
        ,("is_country_leader"           , withBool MsgIsCountryLeader)
        ,("is_demilitarized_zone"       , withBool MsgIsDemilitarizedZone)
        ,("is_faction_leader"           , withBool MsgIsFactionLeader)
        ,("is_female"                   , withBoolHOI4Scope MsgIsFemaleLeader MsgIsFemale)
        ,("is_government_in_exile"      , withBool MsgIsGovernmentInExile)
        ,("is_historical_focus_on"      , withBool MsgIsHistoricalFocusOn)
        ,("is_operative_captured"       , withBool MsgIsOperativeCaptured)
        ,("is_in_faction"               , withBool MsgIsInFaction)
        ,("is_in_home_area"             , withBool MsgIsInHomeArea)
        ,("is_island_state"             , withBool MsgIsIslandState)
        ,("is_major"                    , withBool MsgIsMajor)
        ,("is_puppet"                   , withBool MsgIsPuppet)
        ,("is_subject"                  , withBool MsgIsSubject)
        ,("is_unit_leader"              , withBool MsgIsUnitLeader)
        ,("has_elections"               , withBool MsgHasElections)
        ,("has_resistance"              , withBool MsgHasResistance)
        ,("is_debug"                    , withBool MsgIsDebug)
        ,("impassable"                  , withBool MsgIsImpassable)
        ,("has_any_power_balance"       , withBool MsgHasAnyPowerBalance)
        ,("set_demilitarized_zone"      , withBool MsgSetDemilitarizedZone)
        ,("set_border_war"              , withBool MsgSetBorderWarState)
        ,("set_major"                   , withBool MsgSetMajor)
        ]

-- | Handlers for text/value pairs.
--
-- $textvalue
handlersTextValue :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersTextValue = Tr.fromList
        [("add_offsite_building"        , buildingTypeLevel MsgAddOffsiteBuilding MsgAddOffsiteBuildingVar)
        ,("add_popularity"              , textValue "ideology" "popularity" MsgAddPopularity MsgAddPopularityVar ideologyIconLoc)
        ,("add_power_balance_value"     , addPowerBalanceValue)
        ,("add_days_remove"             , textValueKey "decision" "days" MsgAddDaysRemove MsgAddDaysRemoveVar)
        ,("add_days_mission_timeout"    , textValueKey "mission" "days" MsgAddDaysMissionTimeout MsgAddDaysMissionTimeoutVar)
        ,("core_compliance"             , textValueCompare "occupied_country_tag" "value" "more than" "less than" MsgCoreCompliance MsgCoreComplianceVar flagNoIcon)
        ,("core_resistance"             , textValueCompare "occupied_country_tag" "value" "more than" "less than" MsgCoreResistance MsgCoreResistanceVar flagNoIcon)
        ,("has_volunteers_amount_from"  , textValueCompare "tag" "count" "more than" "less than" MsgHasVolunteersAmountFrom MsgHasVolunteersAmountFromVar flagNoIcon)
        ,("modify_tech_sharing_bonus"   , textValue "id" "bonus" MsgModifyTechSharingBonus MsgModifyTechSharingBonusVar tryLocMaybe) --icon ignored
        ,("power_balance_value"         , textValueCompare "id" "value" "more than" "less than" MsgPowerBalanceValue MsgPowerBalanceValueVar tryLocMaybe)
        ,("set_province_name"           , setProvinceName)
        ,("set_victory_points"          , victoryPoints MsgSetVictoryPoints MsgSetVictoryPointsVar)
        ,("add_victory_points"          , victoryPoints MsgAddVictoryPoints MsgAddVictoryPointsVar)
        ,("stockpile_ratio"             , textValueCompare "archetype" "ratio" "more than" "less than" MsgStockpileRatio MsgStockpileRatioVar tryLocMaybe)
        ,("strength_ratio"              , textValueCompare "tag" "ratio" "more than" "less than" MsgStrengthRatio MsgStrengthRatioVar flagNoIcon)
        ,("remove_building"             , buildingTypeLevel MsgRemoveBuilding MsgRemoveBuildingVar)
        ,("modify_character_flag"       , withNonlocTextValue "flag" "value" MsgCharacterFlag MsgModifyFlag MsgModifyFlagVar) -- Localization/icon ignored
        ,("modify_country_flag"         , withNonlocTextValue "flag" "value" MsgCountryFlag MsgModifyFlag MsgModifyFlagVar) -- Localization/icon ignored
        ,("modify_global_flag"          , withNonlocTextValue "flag" "value" MsgGlobalFlag MsgModifyFlag MsgModifyFlagVar) -- Localization/icon ignored
        ,("modify_state_flag"           , withNonlocTextValue "flag" "value" MsgStateFlag MsgModifyFlag MsgModifyFlagVar) -- Localization/icon ignored
        ,("fighting_army_strength_ratio" , textValueCompare "tag" "ratio" "more than" "less than" MsgFightingArmyStrengthRatio MsgFightingArmyStrengthRatioVar flagNoIcon)
        ,("distance_to"                 , textValueCompare "target" "value" "more than" "less than" MsgDistanceTo MsgDistanceToVar flagNoIcon)
        ,("has_collaboration"           , textValueCompare "target" "value" "more than" "less than" MsgHasCollaboration MsgHasCollaborationVar flagNoIcon)
        ,("casualties_inflicted_by"     , textValueCompare "opponent" "thousands" "more than" "fewer than" MsgCasualtiesInflictedBy MsgCasualtiesInflictedByVar flagNoIcon)
        ,("war_length_with"             , textValueCompare "tag" "months" "more than" "less than" MsgWarLengthWith MsgWarLengthWithVar flagNoIcon)
        ,("ic_ratio"                    , textValueCompare "tag" "ratio" "more than" "less than" MsgIcRatio MsgIcRatioVar flagNoIcon)
        ,("naval_strength_ratio"        , textValueCompare "tag" "ratio" "more than" "less than" MsgNavalStrengthRatio MsgNavalStrengthRatioVar flagNoIcon)
        ,("non_damaged_building_level"  , textValueCompare "building" "level" "more than" "fewer than" MsgNonDamagedBuildingLevel MsgNonDamagedBuildingLevelVar tryLocAndIcon)
        ,("power_balance_weekly_change" , textValueCompare "id" "value" "more than" "less than" MsgPowerBalanceWeeklyChange MsgPowerBalanceWeeklyChangeVar tryLocMaybe)
        ,("has_scientist_level"         , textValueCompare "specialization" "level" "more than" "less than" MsgHasScientistLevel MsgHasScientistLevelVar tryLocMaybe)
        ,("add_scientist_level"         , textValue "specialization" "level" MsgAddScientistLevel MsgAddScientistLevelVar tryLocMaybe)
        ,("add_faction_goal_slot"       , textValue "category" "value" MsgAddFactionGoalSlot MsgAddFactionGoalSlotVar tryLocMaybe)
        ,("become_exiled_in"            , textValue "target" "legitimacy" MsgBecomeExiledIn MsgBecomeExiledInVar flagNoIcon)
        ,("destroy_ships"               , textValue "type" "count" MsgDestroyShips MsgDestroyShipsVar tryLocAndIcon)
        ,("set_political_party"         , textValue "ideology" "popularity" MsgSetPoliticalParty MsgSetPoliticalPartyVar partyIconLoc)
        ,("modify_unit_leader_flag"     , withNonlocTextValue "flag" "value" MsgUnitLeaderFlag MsgModifyFlag MsgModifyFlagVar) -- Localization/icon ignored
        ]

-- | Handlers for text/atom pairs
handlersTextAtom :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersTextAtom = Tr.fromList
        [("has_game_rule"               , textAtom "rule" "option" MsgHasRule tryLoc)
        ,("is_power_balance_side_active" , textAtom "id" "side" MsgIsPowerBalanceSideActive tryLoc)
        ,("has_core_occupation_modifier" , textAtom "occupied_country_tag" "modifier" MsgHasCoreOccupationModifier flagMaybeText)
        ]

-- | Handlers for special complex statements
-- most of these have a non-standard right-hand side which contains multiple fields in brackets
handlersSpecialComplex :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersSpecialComplex = Tr.fromList
        [("add_building_construction"    , addBuildingConstruction)
        ,("construct_building_in_random_province" , constructBuildingInRandomProvince)
        ,("add_doctrine_cost_reduction"  , addDoctrineCostReduction)
        ,("add_province_modifier"        , addProvinceModifier True)
        ,("remove_province_modifier"     , addProvinceModifier False)
        ,("add_equipment_to_stockpile"   , addEquipment)
        ,("add_named_threat"             , addNamedThreat)
        ,("add_opinion_modifier"         , opinion MsgAddOpinion MsgAddOpinionDur MsgAddTradeOpinion)
        ,("add_relation_modifier"        , relationModifier MsgAddRelationModifier True)
        ,("add_relation_rule_override"   , addRelationRuleOverride)
        ,("add_mastery"                  , addMastery False)
        ,("add_daily_mastery"            , addMastery True)
        ,("add_mastery_bonus"            , addMasteryBonus)
        ,("activate_advisor"             , withLookupAtom advisorName MsgActivateAdvisor)
        ,("deactivate_advisor"           , withLookupAtom advisorName MsgDeactivateAdvisor)
        ,("set_can_be_fired_in_advisor_role" , setCanBeFiredInAdvisorRole)
        ,("remove_relation_modifier"     , relationModifier MsgRemoveRelationModifier False)
        ,("has_relation_modifier"        , relationModifier MsgHasRelationModifier False)
        ,("amount_taken_ideas"           , amountTakenIdeas)
        ,("add_scientist_xp"             , addScientistXp)
        ,("gain_xp"                      , gainXp)
        ,("has_resources_in_country"     , hasResourcesInCountry)
        ,("has_resources_in_collection"  , hasResourcesInCollection)
        ,("has_resources_rights"         , hasResourcesRights)
        ,("damage_units"                 , damageUnits)
        ,("num_divisions_in_states"      , numDivisionsInStates)
        ,("set_variable_to_random"       , setVariableToRandom)
        ,("set_temp_variable_to_random"  , setVariableToRandom)
        ,("set_state_province_controller" , setStateProvinceController)
        ,("num_planes_stationed_in_regions" , numPlanesStationedInRegions)
        ,("add_random_trait"             , addRandomTrait)
        ,("force_enable_resistance"      , forceEnableResistance MsgForceEnableResistance)
        ,("force_disable_resistance"     , forceEnableResistance MsgForceDisableResistance)
        ,("add_tech_bonus"               , addTechBonus)
        ,("add_breakthrough_progress"    , addBreakthrough MsgAddBreakthroughProgress MsgBreakthroughProgress)
        ,("add_breakthrough_points"      , addBreakthrough MsgAddBreakthroughPoints MsgBreakthroughPoints)
        ,("add_to_war"                   , addToWar)
        ,("annex_country"                , annexCountry)
        ,("reverse_add_opinion_modifier" , opinion MsgReverseAddOpinion MsgReverseAddOpinionDur MsgReverseAddTradeOpinion)
        ,("build_railway"                , buildRailway)
        ,("can_build_railway"            , canBuildRailway)
        ,("has_railway_connection"       , hasRailwayConnection)
        ,("add_intel"                    , addIntel)
        ,("add_decryption"               , addDecryption)
        ,("country_lock_all_division_template" , countryLockAllDivisionTemplate)
        ,("change_division_template"     , changeDivisionTemplate)
        ,("has_license"                  , hasLicense)
        ,("create_equipment_variant"     , createEquipmentVariant)
        ,("create_wargoal"               , createWargoal)
        ,("remove_wargoal"               , removeWargoal)
        ,("create_unit"                  , createUnit)
        ,("country_event"                , triggerEvent True MsgCountryEvent)
        ,("declare_war_on"               , declareWarOn)
        ,("free_building_slots"          , freeBuildingSlots)
        ,("has_army_size"                , hasArmySize)
        ,("has_navy_size"                , hasNavySize)
        ,("has_deployed_air_force_size"  , hasDeployedAirForceSize)
        ,("has_opinion"                  , hasOpinion MsgHasOpinion)
        ,("has_country_leader"           , hasCountryLeader)
        ,("is_power_balance_in_range"    , powerBalanceRange)
        ,("add_opinion_modifier"         , opinion MsgAddOpinion (\modid what who _years -> MsgAddOpinion modid what who) MsgAddTradeOpinion)
        ,("load_focus_tree"              , loadFocusTree)
        ,("modify_building_resources"    , modifyBuildingResources)
        ,("naval_strength_comparison"    , navalStrengthComparison)
        ,("release_autonomy"             , setAutonomy MsgReleaseAutonomy)
        ,("remove_opinion_modifier"      , opinion MsgRemoveOpinionMod (\modid what who _years -> MsgRemoveOpinionMod modid what who) MsgRemoveTradeOpinion)
        ,("set_autonomy"                 , setAutonomy MsgSetAutonomy)
        ,("set_building_level"           , setBuildingLevel)
        ,("set_politics"                 , setPolitics)
        ,("set_party_name"               , setPartyName)
        ,("start_civil_war"              , startCivilWar)
        ,("start_border_war"             , startBorderWar)
        ,("cancel_border_war"            , cancelBorderWar)
        ,("finalize_border_war"          , finalizeBorderWar)
        ,("set_border_war_data"          , setBorderWarData)
        ,("teleport_armies"              , teleportArmies)
        ,("transfer_navy"                , transferNavy)
        ,("add_equipment_bonus"          , addEquipmentBonus)
        ,("ships_in_area"                , shipsIn "area" getRegionLoc MsgShipsInArea)
        ,("ships_in_state_ports"         , shipsIn "state" getStateLoc MsgShipsInStatePorts)
        ,("has_resources_amount"         , hasResourcesAmount)
        ,("any_province_building_level"  , anyProvinceBuildingLevel)
        ,("compare_autonomy_state"       , compareAutonomyState)
        ,("create_ship"                  , createShip)
        ,("create_railway_gun"           , createRailwayGun)
        ,("complete_special_project"     , projectInBlock MsgCompleteSpecialProject)
        ,("set_division_force_allow_recruiting" , setDivisionForceAllowRecruiting)
        ,("add_mines"                    , addMines)
        ,("collection_size"              , collectionSize)
        ,("add_history_entry"            , addHistoryEntry)
        ,("set_country_leader_name"      , setCountryLeaderName)
        ,("generate_scientist_character" , generateScientistCharacter)
        ,("transfer_ship"                , transferShip)
        ,("add_equipment_subsidy"        , addEquipmentSubsidy)
        ,("add_equipment_production"     , addEquipmentProduction)
        ,("create_production_license"    , createProductionLicense)
        ,("create_faction_from_template" , createFactionFromTemplate)
        ,("remove_country_leader_role"   , removeCountryLeaderRole)
        ,("set_truce"                    , setTruce)
        ,("white_peace"                  , whitePeace)
        ,("puppet"                       , puppetCountry)
        ,("set_power_balance"            , setPowerBalance)
        ,("get_highest_scored_country"   , getHighestScoredCountry)
        ,("add_contested_owner"          , addContestedOwner)
        ,("is_military_industrial_organization" , withLookupAtomKey mioName MsgIsMio)
        ,("has_doctrine"                 , hasDoctrine)
        ,("can_be_country_leader"        , canBeCountryLeader)
        ,("transfer_units_fraction"      , transferUnitsFraction)
        ,("add_resistance_target"        , addResistanceTarget)
        ,("set_nationality"              , setNationality)

        -- Arrays
        -- The array is named on the left in the short form, so any name at all
        -- may stand there: @temp_states = THIS@ names no effect of the game's.
        ,("add_to_temp_array"            , arrayValue MsgAddToTempArray)
        ,("add_to_array"                 , arrayValue MsgAddToArray)
        ,("is_in_array"                  , arrayValue MsgIsInArray)
        ,("remove_from_array"            , arrayValue MsgRemoveFromArray)

        -- Focuses
        ,("has_completed_focus"          , handleFocus MsgHasCompletedFocus)
        ,("complete_national_focus"      , handleFocus MsgCompleteNationalFocus)
        ,("unlock_national_focus"        , handleFocus MsgUnlockNationalFocus)
        ,("focus"                        , handleFocusAnchor MsgFocus) -- used in pre-requisite for focuses
        ,("activate_shine_on_focus"      , handleFocus MsgActivateShineOnFocus)
        ,("deactivate_shine_on_focus"    , handleFocus MsgDeactivateShineOnFocus)
        ,("has_shine_effect_on_focus"    , handleFocus MsgHasShineEffectOnFocus)
        ,("focus_progress"               , focusProgress MsgFocusProgress)
        ,("uncomplete_national_focus"    , focusUncomplete MsgUncompleteNationalFocus)
        ,("reduce_focus_completion_cost" , reduceFocusCompletionCost)

        -- Events
        ,("news_event"                   , triggerEvent False MsgNewsEvent)
        ,("state_event"                  , triggerEvent True MsgStateEvent)
        ,("unit_leader_event"            , triggerEvent False MsgUnitLeaderEvent)
        ,("operative_leader_event"       , triggerEvent False MsgOperativeEvent)

        -- Flags
        ,("set_character_flag"           , setFlag MsgCharacterFlag)
        ,("set_country_flag"             , setFlag MsgCountryFlag)
        ,("set_global_flag"              , setFlag MsgGlobalFlag)
        ,("set_state_flag"               , setFlag MsgStateFlag)
        ,("set_unit_leader_flag"         , setFlag MsgUnitLeaderFlag)
        ,("has_character_flag"           , hasFlag MsgCharacterFlag)
        ,("has_country_flag"             , hasFlag MsgCountryFlag)
        ,("has_global_flag"              , hasFlag MsgGlobalFlag)
        ,("has_state_flag"               , hasFlag MsgStateFlag)
        ,("has_unit_leader_flag"         , hasFlag MsgUnitLeaderFlag)

        -- Variables
        ,("set_variable"                 , setVariable MsgSetVariable MsgSetVariableVal)
        ,("set_temp_variable"            , setVariable MsgSetTempVariable MsgSetTempVariableVal)
        ,("add_to_variable"              , setVariable MsgAddVariable MsgAddVariableVal)
        ,("add_to_temp_variable"         , setVariable MsgAddTempVariable MsgAddTempVariableVal)
        ,("subtract_from_variable"       , setVariable MsgSubVariable MsgSubVariableVal)
        ,("subtract_from_temp_variable"  , setVariable MsgSubTempVariable MsgSubTempVariableVal)
        ,("multiply_variable"            , setVariable MsgMulVariable MsgMulVariableVal)
        ,("multiply_temp_variable"       , setVariable MsgMulTempVariable MsgMulTempVariableVal)
        ,("modulo_temp_variable"         , setVariable MsgModTempVariable MsgModTempVariableVal)
        ,("divide_variable"              , setVariable MsgDivVariable MsgDivVariableVal)
        ,("divide_temp_variable"         , setVariable MsgDivTempVariable MsgDivTempVariableVal)
        ,("is_variable_equal"            , setVariable MsgEquVariable MsgEquVariableVal)
        ,("check_variable"               , checkVariable MsgCheckVariable MsgCheckVariableVal)
        ,("clamp_variable"               , clampVariable MsgClampVariableValVal MsgClampVariableValVar MsgClampVariableVarVal MsgClampVariableVarVar)
        ,("clamp_temp_variable"          , clampVariable MsgClampTempVariableValVal MsgClampTempVariableValVar MsgClampTempVariableVarVal MsgClampTempVariableVarVar)
        ,("export_to_variable"           , exportVariable)

        -- Decisions
        ,("activate_decision"            , locandid MsgActivateDecision)
        ,("remove_decision"              , locandid MsgRemoveDecision)
        ,("remove_decision_on_cooldown"  , locandid MsgRemoveDecisionOnCooldown)
        ,("activate_mission"             , locandid MsgActivateMission)
        ,("remove_mission"               , locandid MsgRemoveMission)
        ,("has_active_mission"           , locandid MsgHasActiveMission)
        ,("activate_targeted_decision"   , textAtomKey "target" "decision" MsgActivateTargetedDecision flagMaybeText)
        ,("remove_targeted_decision"     , textAtomKey "target" "decision" MsgRemoveTargetedDecision flagMaybeText)
        ,("unlock_decision_tooltip"      , unlockDecisionTooltip)

        -- Tooltips
        ,("show_unit_leaders_tooltip"    , showUnitLeader)
        ,("character_list_tooltip"       , characterListTooltip)
        ,("set_division_template_lock"   , setDivisionTemplateLock)
        ,("clear_division_template_cap"  , clearDivisionTemplateCap)
        ,("add_units_to_division_template" , addUnitsToDivisionTemplate)
        ,("set_division_template_cap"    , setDivisionTemplateCap)
        ,("mio"                          , mioScope)
        ,("show_mio_tooltip"             , mioTooltip MsgShowMio)
        ,("unlock_military_industrial_organization_tooltip" , mioTooltip MsgUnlockMio)
        ,("unlock_mio_trait_tooltip"     , mioTooltip MsgUnlockMioTrait)
        ,("unlock_mio_policy_tooltip"    , mioTooltip MsgUnlockMioPolicy)
        ,("complete_mio_trait"           , mioTooltip MsgCompleteMioTrait)
        -- Written inside a modifier block, where 'modifierMSG' handles it; this
        -- is for anywhere else it may turn up.
        ,("custom_modifier_tooltip"      , tooltipWith MsgCustomModifierTooltip)
        -- What one option of an event comes to, for an effect that will offer
        -- the player that event.
        ,("event_option_tooltip"         , eventOptionTooltip)
        ,("custom_override_tooltip"      , customOverrideTooltip)
        ]

-- | Handlers for "ideas", which include character traits, national spirits, laws, and more
handlersIdeas :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersIdeas = Tr.fromList
        [("has_idea"                    , handleIdeas False MsgHasIdea)
        ,("add_ideas"                   , handleIdeas True MsgAddIdea)
        ,("remove_ideas"                , handleIdeas False MsgRemoveIdea)
        ,("add_timed_idea"              , handleTimedIdeas MsgAddTimedIdea MsgAddTimedIdeaMonths MsgAddTimedIdeaVar)
        ,("modify_timed_idea"           , handleTimedIdeas MsgModifyTimedIdea MsgModifyTimedIdeaMonths MsgModifyTimedIdeaVar)
        ,("swap_ideas"                  , handleSwapIdeas)
        ,("show_ideas_tooltip"          , showIdea)
        ]

-- | Handlers for miscellaneous statements
handlersMisc :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersMisc = Tr.fromList
        [("add_ace"                     , addAce)
        ,("add_ai_strategy"             , addAiStrategy)
        ,("add_autonomy_ratio"          , addAutonomyRatio MsgAddAutonomyRatio MsgAddAutonomyRatioVar)
        ,("add_autonomy_score"          , addAutonomyRatio MsgAddAutonomyScore MsgAddAutonomyScoreVar)
        ,("add_field_marshal_role"      , addFieldMarshalRole MsgAddFieldMarshalRole)
        ,("create_field_marshal"        , addFieldMarshalRole MsgAddFieldMarshalRole) -- deprecated
        ,("add_corps_commander_role"    , addFieldMarshalRole MsgAddCorpsCommanderRole)
        ,("create_corps_commander"      , addFieldMarshalRole MsgAddCorpsCommanderRole) -- deprecated
        ,("add_naval_commander_role"    , addFieldMarshalRole MsgAddNavalCommanderRole)
        ,("create_navy_leader"          , addFieldMarshalRole MsgAddNavalCommanderRole) -- deprecated
        ,("add_advisor_role"            , addAdvisorRole)
        ,("remove_advisor_role"         , removeAdvisorRole)
        ,("add_country_leader_role"     , addLeaderRole)
        ,("create_country_leader"       , createLeader)
        ,("create_operative_leader"     , createOperativeLeader)
        ,("promote_character"           , promoteCharacter)
        ,("damage_building"             , damageBuilding)
        ,("delete_unit"                 , deleteUnits MsgDeleteUnit)
        ,("delete_unit_template_and_units" , deleteUnits MsgDeleteUnitTemplateAndUnits)
        ,("delete_units"                , deleteUnits MsgDeleteUnits)
        ,("division_template"           , divisionTemplate)
        ,("army_manpower_in_state"      , divisionsInState MsgArmyManpowerInState)
        ,("divisions_in_state"          , divisionsInState MsgDivisionsInState)
        ,("divisions_in_border_state"   , divisionsInState MsgDivisionsInBorderState)
        ,("add_country_leader_trait"    , addRemoveLeaderTrait MsgAddCountryLeaderTrait)
        ,("remove_country_leader_trait" , addRemoveLeaderTrait MsgRemoveCountryLeaderTrait)
        ,("add_unit_leader_trait"       , addRemoveUnitTrait MsgAddUnitLeaderTrait)
        ,("remove_unit_leader_trait"    , addRemoveUnitTrait MsgRemoveUnitLeaderTrait)
        ,("add_timed_unit_leader_trait" , addTimedTrait)
        ,("swap_ruler_traits"           , swapLeaderTrait)
        ,("swap_country_leader_traits"  , swapLeaderTrait)
        ,("add_resource"                , addResource)
        ,("date"                        , handleDate "After" "Before")
        ,("has_start_date"              , handleDate "Game initially started after" "Game initially started before")
        ,("random"                      , random)
        ,("random_list"                 , randomList)

        -- Special
        ,("add_trait"           , handleTrait True)
        ,("remove_trait"        , handleTrait False)
        ,("diplomatic_relation" , diplomaticRelation)
        ,("give_resource_rights" , giveResourceRights)
        ,("has_character"       , withCharacter MsgHasCharacter)
        ,("retire_character"    , withCharacter MsgRetireCharacter)
        ,("has_dlc"             , hasDlc)
        ,("has_wargoal_against" , hasWarGoalAgainst)
        ,("region"              , withRegion)
        ,("send_equipment"      , sendEquipment)
        ,("set_capital"         , setCapital MsgSetCapital)
        ,("set_character_name"  , setCharacterName)
        ,("set_popularities"    , setPopularities)
        ,("set_rule"            , setRule MsgSetRule)
        ,("set_technology"      , setTechnology)

        ,("effect_tooltip"      , effectTooltip) -- shows the effects but doesn't execute them, don't know if I want it to show up in the parser
        ]

-- | Handlers for ignored statements
handlersIgnored :: (HOI4Info g, Monad m) => Trie (StatementHandler g m)
handlersIgnored = Tr.fromList
        [("custom_tooltip", return $ return [])
        ,("display_individual_scopes", return $ return [])
        ,("play_song"     , return $ return [])
        ,("scoped_play_song", return $ return [])
        ,("career_profile_step_missiolini", return $ return [])
        ,("goto"          , return $ return [])
        ,("log"           , return $ return [])
        ,("required_personality", return $ return[]) -- From the 1.30 patch notes: "The required_personality field will now be ignored"
        ,("highlight"     , return $ return [])
        -- Redraws the focus tree so that the branches it allows are worked out
        -- again. Nothing of the country changes by it.
        ,("mark_focus_tree_layout_dirty", return $ return [])
        ,("force_update_dynamic_modifier", return $ return [])
        -- Keeps the tooltip of a scope showing even where the scope catches
        -- nothing, so that a reader is told the effect is there rather than
        -- shown a gap. The wiki works no conditions out and so lists what a
        -- scope does whatever it catches, which is what this asks for anyway.
        ,("visible_when_empty", return $ return [])
        ,("picture"       , return $ return []) -- Some modifiers have custom pictures
        ]

-- | Extract the appropriate message(s) from a single statement. Note that this
-- may produce many lines (via 'ppMany'), since some statements are compound.
--
-- A statement standing under a @NOT@ goes by what 'negationSupport' says of it.
-- One whose handler can say it the other way about is left to that handler --
-- an @any_@ scope by way of the @all_@ scope it comes to, and the other way
-- about -- one that is no condition is written as it stands, and anything else
-- is written as holding and denied ('negationFallback').
ppOne :: forall g m. (HOI4Info g, Monad m) => StatementHandler g m
-- The statement is the one being written out, and so the one whose own words
-- the game has for it are wanted, until one inside it is dispatched in its turn.
ppOne stmt = withDispatched (dispatchedName stmt) $ do
    negated <- getNegated
    if not negated then dispatch stmt else do
        support <- negationSupport stmt
        msgs <- case support of
            Native -> maybe (dispatch stmt) ($ stmt) (pairedIterator stmt)
            Neutral -> withNegated False (dispatch stmt)
            Unsupported -> negationFallback =<< withNegated False (dispatch stmt)
        reportNegation stmt support msgs
        return msgs
    where
        dispatchedName (Statement (GenericLhs label _) _ _) = Just (T.toLower label)
        dispatchedName _ = Nothing
        dispatch s@[pdx| %lhs = %rhs |] = ppOne' s lhs rhs
        dispatch s@[pdx| %lhs > %rhs |] = ppOne' s lhs rhs
        dispatch s@[pdx| %lhs < %rhs |] = ppOne' s lhs rhs
        dispatch s = preStatement s
        pairedIterator :: GenericStatement -> Maybe (StatementHandler g m)
        pairedIterator (Statement (GenericLhs label _) _ _) = do
            other <- HM.lookup (T.toLower label) iteratorPairs
            Tr.lookup (TE.encodeUtf8 other) (ppHandlers :: Trie (StatementHandler g m))
        pairedIterator _ = Nothing

-- | What becomes of a statement standing under a @NOT@; see 'NegationSupport'.
--
-- A handler says its statement the other way about where it asks whether a NOT
-- is in force: the logical blocks and @count_triggers@, the scopes standing for
-- one thing every condition in them is asked of, the paired @any_@ and @all_@
-- scopes, a yes-or-no condition, an inlined scripted trigger, and a number
-- compared one way that the game has words for comparing.
negationSupport :: forall g m. (HOI4Info g, Monad m) =>
    GenericStatement -> PPT g m NegationSupport
negationSupport stmt = case stmt of
    Statement (GenericLhs label _) _ rhs -> byName (T.toLower label) label rhs
    Statement (IntLhs _) _ (CompoundRhs body) -> asBlock body
    _ -> return Unsupported
    where
        byName name label rhs
            | name `elem` ["limit", "prioritize", "tooltip"] = return Neutral
            | name `elem` ["not", "count_triggers", "custom_trigger_tooltip"] = return Native
            | name `elem` blocks || HM.member name iteratorPairs = case rhs of
                CompoundRhs body -> asBlock body
                _ -> return Unsupported
            | Just e <- HM.lookup name gameTextTable
            , deniable (gtWording e) || comparesNumber (gtWording e) = return Native
            | isYesNo rhs, inTable handlersYesNo name || inTable handlersFlagOrYesNo name = return Native
            | inTable handlersIgnored name = return Neutral
            | inTable ppHandlers name = return Unsupported
            | otherwise = case rhs of
                CompoundRhs body
                    | isTag label || ".owner" `T.isSuffixOf` name -> asBlock body
                    | otherwise -> do
                        characters <- getCharacters
                        maybe (return Unsupported) (const (asBlock body))
                              (lookupCharacter label characters)
                GenericRhs t [] | T.toLower t `elem` ["yes", "no"] -> do
                    effects <- getScriptedEffects
                    triggers <- getScriptedTriggers
                    return $ if HM.member label triggers && not (HM.member label effects)
                        then Native else Unsupported
                _ -> return Unsupported
        -- A block is said the other way about by saying its conditions the other
        -- way about under a heading asking for one of them. Where there are
        -- several and none of them can be, that heading would stand over lines
        -- each denied under a heading of its own, and the block reads better
        -- denied as a whole, its own heading saying what its conditions are
        -- together.
        asBlock body = do
            supports <- filter (/= Neutral) <$> traverse negationSupport body
            return $ if length supports <= 1 || Native `elem` supports
                then Native else Unsupported
        inTable :: Trie (StatementHandler g m) -> Text -> Bool
        inTable table name = Tr.member (TE.encodeUtf8 name) table
        -- The logical blocks, and the scopes that stand for one thing, of which
        -- every condition in them is asked.
        blocks =
            [ "and", "or", "hidden_trigger"
            , "root", "prev", "prev.prev", "prev.prev.prev", "from", "from.from", "from.from.from"
            , "owner", "overlord", "root.overlord", "faction_leader", "controller", "capital_scope"
            , "event_target", "var" ]
        isYesNo (GenericRhs t []) = T.toLower t `elem` ["yes", "no", "false"]
        isYesNo _ = False
        -- A number compared with @>@ or @<@ is said the other way about by its
        -- handler: in the game's words for the other comparison where it has
        -- them, and denied in the handler's own words where it has not. A
        -- number compared with @=@, or held in a variable, is not in the game's
        -- words, and is denied as its handler wrote it.
        comparesNumber Compare {}
            | Statement _ op rhs <- stmt = op /= OpEq && isJust (floatRhs rhs :: Maybe Double)
        comparesNumber _ = False

-- | The @any_@ and @all_@ scopes that go over the same things, each way round.
-- Denied, one comes to the other with its conditions denied. A scope going over
-- something only one of the two does, or whose handler writes its body out by
-- other means, is left out, and is written as holding and denied.
iteratorPairs :: HM.HashMap Text Text
iteratorPairs = HM.fromList (pairs ++ [ (b, a) | (a, b) <- pairs ])
    where
        pairs =
            [ ("any_allied_country", "all_allied_country")
            , ("any_army_leader", "all_army_leader")
            , ("any_character", "all_character")
            , ("any_controlled_state", "all_controlled_state")
            , ("any_core_state", "all_core_state")
            , ("any_country", "all_country")
            , ("any_country_with_original_tag", "all_country_with_original_tag")
            , ("any_country_with_original_tag_of", "all_country_with_original_tag_of")
            , ("any_enemy_country", "all_enemy_country")
            , ("any_guaranteed_country", "all_guaranteed_country")
            , ("any_navy_leader", "all_navy_leader")
            , ("any_neighbor_country", "all_neighbor_country")
            , ("any_neighbor_state", "all_neighbor_state")
            , ("any_occupied_country", "all_occupied_country")
            , ("any_operative_leader", "all_operative_leader")
            , ("any_other_country", "all_other_country")
            , ("any_owned_state", "all_owned_state")
            , ("any_state", "all_state")
            , ("any_subject_country", "all_subject_countries")
            , ("any_unit_leader", "all_unit_leader")
            ]

-- | With @report_game_text@ set, write a line to the log for each statement
-- standing under a @NOT@, saying how it came to be worded: with a negated key of
-- the game's, by its own handler, with the English of its line edited, or under
-- a heading denying it.
reportNegation :: (HOI4Info g, Monad m) =>
    GenericStatement -> NegationSupport -> IndentedMessages -> PPT g m ()
reportNegation stmt support msgs = do
    report <- gets (reportGameText . getSettings)
    when report $ withCurrentFile $ \file ->
        traceM . T.unpack . T.intercalate "\t" $ ["NEG", T.pack file, name, how]
    where
        name = case stmt of
            Statement (GenericLhs label _) _ _ -> label
            Statement (IntLhs n) _ _ -> T.pack (show n)
            _ -> "?"
        how = case (support, isBlock, map snd msgs) of
            (Neutral, _, _) -> "neutral"
            (Native, True, _) -> "block"
            (_, _, MsgGameText { scriptMessageKey = key, scriptMessageNegated = True } : _) -> "key\t" <> key
            (_, _, MsgNegatedClause {} : _) -> "clause"
            (_, _, MsgNot : _) -> "noneof"
            (Native, _, _) -> "handler"
            _ -> "fallback"
        -- A block said the other way about is reported by its conditions, each
        -- of which comes through here in its turn. A condition the game has
        -- words for denying is one condition however its script is laid out.
        isBlock = case stmt of
            Statement (GenericLhs label _) _ (CompoundRhs _) ->
                not (maybe False (deniable . gtWording) (HM.lookup (T.toLower label) gameTextTable))
            Statement _ _ (CompoundRhs _) -> True
            _ -> False
ppOne' :: (HOI4Info g, Monad m) =>
    GenericStatement
    -> Lhs lhs
    -> Rhs Void Void
    -> PPT g m IndentedMessages
ppOne' stmt lhs rhs = case lhs of
    GenericLhs label _ -> case Tr.lookup (TE.encodeUtf8 (T.toLower label)) ppHandlers of
        Just handler -> handler stmt
        -- default
        Nothing -> if isTag label
             then case rhs of
                CompoundRhs scr ->
                    withCurrentIndent $ \_ -> do -- force indent level at least 1
                        lflag <- plainMsg' . (<>"<!-- " <> label <> " -->" <>":") =<< flagText (Just HOI4Country) label
                        scriptMsgs <- scope HOI4Country $
                            withThisIdent (Just (ScopeValTag label)) $ conditionsBody scr
                        return (lflag : scriptMsgs)
                _ -> preStatement stmt
             else case rhs of
                CompoundRhs scr -> do
                    characters <- getCharacters
                    case lookupCharacter label characters of
                        Just charid -> withCurrentIndent $ \_ -> do  -- force indent level at least 1
                            scriptMsgs <- withCurrentCharacter label $
                                            scope HOI4ScopeCharacter $ conditionsBody scr
                            foldCharacter (cha_loc_name charid) scriptMsgs
                        _
                            | any (`T.isSuffixOf` label) [".owner",".OWNER",".Owner"] -> withCurrentIndent $ \_ -> do -- force indent level at least 1
                                    let labelstrip
                                            | ".owner" `T.isSuffixOf` label = fromMaybe "<!--CHECK SCRIPT-->" (T.stripSuffix ".owner" label)
                                            | ".Owner" `T.isSuffixOf` label = fromMaybe "<!--CHECK SCRIPT-->" (T.stripSuffix ".Owner" label)
                                            | ".OWNER" `T.isSuffixOf` label = fromMaybe "<!--CHECK SCRIPT-->" (T.stripSuffix ".OWNER" label)
                                            | otherwise = label
                                    stateloc <-
                                        if all isDigit $ T.unpack labelstrip
                                        then getStateLoc $ read (T.unpack labelstrip)
                                        else do
                                            mstate <- eGetState (Left labelstrip)
                                            return $ fromMaybe "<!--CHECK SCRIPT-->" mstate
                                    lowner <- msgToPP' $ MsgOwnerOfSCOPE stateloc
                                    scriptMsgs <- scope HOI4Country $ conditionsBody scr
                                    return (lowner : scriptMsgs)
                            | otherwise -> preStatement stmt
                GenericRhs t []
                    | T.toLower t == "no"|| T.toLower t == "yes" -> do
                        scripteffect <- getScriptedEffects
                        scripttrigger <- getScriptedTriggers
                        case HM.lookup label scripteffect of
                            Just effect -> ppScriptedBlock "Scripted Effect: " label effect stmt
                            _ -> case HM.lookup label scripttrigger of
                                Just trigger -> ppScriptedBlock "Scripted Trigger: " label trigger stmt
                                _ -> preStatement stmt
                -- A building's own name is a trigger for how many levels of
                -- it a state has. The buildings are read from the game's
                -- files, so a new one needs no entry in the tables above.
                _ -> do
                    blds <- getBuildings
                    if HM.member label blds
                        then buildingLevel label stmt
                        else preStatement stmt
    AtLhs _ -> return [] -- don't know how to handle these
    IntLhs n -> do -- Treat as a province tag
        case rhs of
            CompoundRhs scr -> do
                        state_loc <- getStateLoc n
                        header <- msgToPP (MsgState state_loc)
                        scriptMsgs <- scope HOI4ScopeState $
                            withThisIdent (Just (ScopeValState n)) $ conditionsBody scr
                        return (header ++ scriptMsgs)
            _ -> preStatement stmt
    CustomLhs _ -> preStatement stmt

-- | Quote the text in italics, as 'Text'.
iquotes't :: Text -> Text
iquotes't = Doc.doc2text . iquotes

-- | An event named the way a reader can find it: its title, with the id in a
-- comment for whoever edits the page.
--
-- The title belongs to that event, so whatever the pronouns mean in the
-- script in hand must not be filled into it. Its own FROM is whoever fires
-- it, where everything that does belongs to one country; its ROOT -- the
-- recipient -- is not known here.
ppEventLoc :: (HOI4Info g, Monad m) => Text -> PPT g m Text
ppEventLoc id = do
    mfirer <- eventFirerTag id
    loc <- withRootIdent Nothing $ withFromIdent (ScopeValTag <$> mfirer) $
        getEventTitle id -- Note: Hidden events often have empty titles, see e.g. fetishist_flavor.400
    case loc of
        (Just t) | T.length (T.strip t) /= 0 -> return $ "<!-- " <> id <> " -->" <> iquotes't t -- TODO: Add link if possible
        _ -> return $ typewriterText id
