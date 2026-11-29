{-|
Module      : HOI4.Settings
Description : Interface for Hearts of Iron IV backend
-}
module HOI4.Settings (
        HOI4 (..)
    ,   module HOI4.Types
    ) where

import Debug.Trace (trace)

import Control.Monad (join, when, forM, forM_, filterM, void, unless)
import Control.Monad.Trans (MonadIO (..), liftIO)
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks)
import Control.Monad.State (MonadState (..), StateT (..), modify, gets)

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Data.Text as T

import Data.Maybe (fromMaybe, isJust, listToMaybe)

import Language.Haskell.TH.Syntax (nameBase)

import System.Directory (getDirectoryContents, doesFileExist, doesDirectoryExist)
import System.FilePath ((</>), isExtensionOf)
import System.IO (hPutStrLn, stderr)

import Abstract -- everything
import FileIO (buildPath, readScript)
import ParseWarnings (ParseWarning (..), warnM)
import QQ (pdx)
import SettingsTypes ( PPT, Settings (..)
                     , IsGame (..), IsGameData (..), IsGameState (..)
                     , getGameL10nRaw
                     , safeIndex, safeLast)
import HOI4.Types -- everything
import HOI4.Localization
import HOI4.GameTextCitations (Citation (..), Relation (..), citations)
import HOI4.GameTextTable ( GameTextEntry (..), Sentence (..), Override (..)
                          , composedText, gameTextTable, ideaSlots, placeholderNames, wordingSentences)
import HOI4.WikiTables (tagAliases, buildingIconTable)
import Yaml (LocEntry (..))

-- Handlers
import HOI4.Common (checkHandlerTables)
import HOI4.Coverage (writeHOI4Coverage)
import HOI4.Documentation (noGameDocs, readGameDocs)
import HOI4.Decisions (parseHOI4Decisioncats, writeHOI4DecisionCats
                      ,parseHOI4Decisions, writeHOI4Decisions)
import HOI4.EventSources -- everything
import HOI4.Ideas (parseHOI4Ideas
    --, writeHOI4Ideas
    )
import HOI4.Modifiers (
                      parseHOI4OpinionModifiers, writeHOI4OpinionModifiers, writeHOI4OpinionModifiers'
                    , parseHOI4DynamicModifiers, writeHOI4DynamicModifiers
                    , parseHOI4Modifiers)
import HOI4.NationalFocus(parseHOI4NationalFocuses, writeHOI4NationalFocuses)
import HOI4.FocusModules (writeHOI4FocusModules)
import HOI4.Events (parseHOI4Events, writeHOI4Events)
import HOI4.CharactersAndTraits (parseHOI4Characters, parseHOI4CountryLeaderTraits, parseHOI4UnitLeaderTraits)

import HOI4.TechAndEquipment (parseHOI4TechnologiesPath, writeHOI4Technologies, parseHOI4UnitTags, parseHOI4Units)
import HOI4.Misc (parseHOI4CountryHistory
                 , parseHOI4Terrain, parseHOI4Ideology
                 , parseHOI4Effects, parseHOI4Triggers
                 , parseHOI4BopRanges, parseHOI4ModifierDefinitions
                 , parseHOI4Buildings, parseHOI4MioNames
                 , parseHOI4ScriptedLoc
                 , parseHOI4ScriptConstants
                 , parseHOI4LocKeys)

-- | Temporary (?) fix for CHI and PRC both localizing to "China"
-- The wiki keeps "China" for CHI and names PRC after the state it holds at the
-- start, "Chinese Soviet Republic", so the clash is broken on PRC's side.
-- Can be extended/removed as necessary
fixLocalization :: Settings -> Settings
fixLocalization s =
    let
        lan  = language s
        l10n = gameL10n s
        l10nForLan = HM.findWithDefault HM.empty lan l10n
        findKey key = content $ HM.findWithDefault (LocEntry 0 key) key l10nForLan
        prcLoc = findKey "PRC"
        prcPartyLoc = findKey "PRC_communism"
        -- A key with no entry comes back as itself, so fall back to the tag
        -- rather than putting "PRC_communism" on the page as a country name.
        newPrcLoc = if prcPartyLoc == "PRC_communism"
                        then prcLoc <> " (PRC)"
                        else prcPartyLoc
        newL10n = HM.insert "PRC" (LocEntry 0 newPrcLoc) l10nForLan
    in
        if prcLoc == findKey "CHI" then
            trace ("Note: Applying localization fix for CHI/PRC: " ++ show prcLoc ++ " -> " ++ show newPrcLoc) $
                s { gameL10n = HM.insert lan newL10n l10n }
        else
            trace "Warning: fixLocalization hack for CHI/PRC in HOI4/Settings.hs no longer needed!" s

-- | HOI4 game type. This is only interesting for its instances.
data HOI4 = HOI4
instance IsGame HOI4 where
    readScripts  = readHOI4Scripts
    parseScripts = parseHOI4Scripts
    writeScripts = writeHOI4Scripts
    data GameData HOI4 = HOI4D { hoi4d :: HOI4Data }
    data GameState HOI4 = HOI4S { hoi4s :: HOI4State }
    runWithInitState HOI4 settings st =
        void (runReaderT
                (runStateT st (HOI4D $ HOI4Data {
                    hoi4settings = fixLocalization settings
                ,   hoi4events = HM.empty
                ,   hoi4eventScripts = HM.empty
                ,   hoi4decisioncatScripts = HM.empty
                ,   hoi4decisioncats = HM.empty
                ,   hoi4decisions = HM.empty
                ,   hoi4decisionScripts = HM.empty
                ,   hoi4ideas = HM.empty
                ,   hoi4ideaScripts = HM.empty
                ,   hoi4opmods = HM.empty
                ,   hoi4opmodScripts = HM.empty
                ,   hoi4eventTriggers = HM.empty
                ,   hoi4decisionTriggers = HM.empty
                ,   hoi4onactionsScripts = HM.empty
                ,   hoi4dynamicmodifiers = HM.empty
                ,   hoi4dynamicmodifierScripts = HM.empty
                ,   hoi4modifiers = HM.empty
                ,   hoi4modifierScripts = HM.empty
                ,   hoi4nationalfocusScripts = HM.empty
                ,   hoi4nationalfocus = HM.empty
                ,   hoi4countryHistory = HM.empty
                ,   hoi4initialvariables = HM.empty
                ,   hoi4countryHistoryScripts = HM.empty
                ,   hoi4characterScripts = HM.empty
                ,   hoi4characters = HM.empty
                ,   hoi4countryleadertraitScripts = HM.empty
                ,   hoi4countryleadertraits = HM.empty
                ,   hoi4unitleadertraitScripts = HM.empty
                ,   hoi4unitleadertraits = HM.empty
                ,   hoi4terrainScripts = HM.empty
                ,   hoi4terrain = []
                ,   hoi4unittagScripts = HM.empty
                ,   hoi4unittag = []
                ,   hoi4unitScripts = HM.empty
                ,   hoi4unit = []
                ,   hoi4ideologyScripts = HM.empty
                ,   hoi4ideology = HM.empty
                ,   hoi4chartoken = HM.empty

                ,   hoi4scriptedeffectScripts = HM.empty
                ,   hoi4scriptedeffects = HM.empty
                ,   hoi4scriptedtriggerScripts = HM.empty
                ,   hoi4scriptedtriggers = HM.empty
                ,   hoi4modifierdefinitionScripts = HM.empty
                ,   hoi4modifierdefinitions = HM.empty
                ,   hoi4bopScripts = HM.empty
                ,   hoi4bops = HM.empty
                ,   hoi4techScripts = HM.empty
                ,   hoi4techs = HM.empty
                ,   hoi4buildingScripts = HM.empty
                ,   hoi4buildings = HM.empty
                ,   hoi4mioScripts = HM.empty
                ,   hoi4mionames = HM.empty
                ,   hoi4mioincludes = HM.empty
                ,   hoi4scriptedlocScripts = HM.empty
                ,   hoi4scriptedloc = HM.empty
                ,   hoi4scriptconstantScripts = HM.empty
                ,   hoi4scriptconstants = HM.empty
                ,   hoi4extraScripts = HM.empty
                ,   hoi4lockeys = []
                ,   hoi4modkeys = []
                ,   hoi4gamedocs = noGameDocs
                }))
                (HOI4S $ HOI4State {
                    hoi4currentFile = Nothing
                ,   hoi4currentIndent = Nothing
                ,   hoi4scopeStack = []
                ,   hoi4IsInEffect = False
                ,   hoi4expandedBlocks = []
                ,   hoi4currentCharacter = Nothing
                ,   hoi4rootIdent = Nothing
                ,   hoi4fromIdent = Nothing
                ,   hoi4identStack = []
                ,   hoi4Negated = False
                ,   hoi4Junction = AllOf
                ,   hoi4PendingJunction = AllOf
                ,   hoi4Dispatched = Nothing
                }))
    type Scope HOI4 = HOI4Scope
    -- What the new scope stands for is not known here, only its type; whoever
    -- does know calls 'withThisIdent' just inside to fill the unknown in.
    scope s = local $ \(HOI4S st) -> HOI4S $
        st { hoi4scopeStack = s : hoi4scopeStack st
           , hoi4identStack = Nothing : hoi4identStack st }
    getCurrentScope = asks $ listToMaybe . hoi4scopeStack . hoi4s
    getPrevScope = asks $ safeIndex 1 . hoi4scopeStack . hoi4s
    getPrevScopeCustom i = asks $ safeIndex i . hoi4scopeStack . hoi4s
    getRootScope = asks $ safeLast . hoi4scopeStack . hoi4s
    getScopeStack = asks $ hoi4scopeStack . hoi4s
    getIsInEffect = asks $ hoi4IsInEffect . hoi4s
    -- Going into effects, or into a @limit@, leaves any @NOT@ outside behind:
    -- what a block does, and what it picks from, are not what the NOT denies.
    setIsInEffect b = local $ \(HOI4S st) -> HOI4S $
        st { hoi4IsInEffect = b, hoi4Negated = False }
    getExpandedBlocks = asks $ hoi4expandedBlocks . hoi4s
    withExpandedBlock name = local $ \(HOI4S st) -> HOI4S $
        st { hoi4expandedBlocks = name : hoi4expandedBlocks st }
    getCurrentCharacter = asks $ hoi4currentCharacter . hoi4s
    withCurrentCharacter name = local $ \(HOI4S st) -> HOI4S $
        st { hoi4currentCharacter = Just name }

instance HOI4Info HOI4 where
    getRootIdent = asks $ hoi4rootIdent . hoi4s
    withRootIdent mv = local $ \(HOI4S st) -> HOI4S $ st { hoi4rootIdent = mv }
    getFromIdent = asks $ hoi4fromIdent . hoi4s
    withFromIdent mv = local $ \(HOI4S st) -> HOI4S $ st { hoi4fromIdent = mv }
    getThisIdent = asks $ join . listToMaybe . hoi4identStack . hoi4s
    withThisIdent mv = local $ \(HOI4S st) -> HOI4S $
        st { hoi4identStack = mv : drop 1 (hoi4identStack st) }
    getPrevIdent = asks $ join . safeIndex 1 . hoi4identStack . hoi4s
    getNegated = asks $ hoi4Negated . hoi4s
    withNegated b = local $ \(HOI4S st) -> HOI4S $ st { hoi4Negated = b }
    getJunction = asks $ hoi4Junction . hoi4s
    withJunction j = local $ \(HOI4S st) -> HOI4S $ st { hoi4Junction = j }
    getPendingJunction = asks $ hoi4PendingJunction . hoi4s
    withPendingJunction j = local $ \(HOI4S st) -> HOI4S $ st { hoi4PendingJunction = j }
    getDispatched = asks $ hoi4Dispatched . hoi4s
    withDispatched name = local $ \(HOI4S st) -> HOI4S $ st { hoi4Dispatched = name }
    getEventTitle eid = do
        HOI4D ed <- get
        let evts = hoi4events ed
            mevt = HM.lookup eid evts
        case mevt of
            Nothing -> return Nothing
            Just evt -> case hoi4evt_title evt of
                [] -> return Nothing
                [HOI4EvtTitleSimple key] -> getGameL10nIfPresent key
                _titles -> return Nothing
    getEventScripts = do
        HOI4D ed <- get
        return (hoi4eventScripts ed)
    setEventScripts scr = modify $ \(HOI4D ed) -> HOI4D $ ed {
            hoi4eventScripts = scr
        }
    getEvents = do
        HOI4D ed <- get
        return (hoi4events ed)
    getIdeaScripts = do
        HOI4D ed <- get
        return (hoi4ideaScripts ed)
    getIdeas = do
        HOI4D ed <- get
        return (hoi4ideas ed)
    getDecisioncatScripts = do
        HOI4D ed <- get
        return (hoi4decisioncatScripts ed)
    getDecisionScripts = do
        HOI4D ed <- get
        return (hoi4decisionScripts ed)
    getDecisioncats = do
        HOI4D ed <- get
        return (hoi4decisioncats ed)
    getDecisions = do
        HOI4D ed <- get
        return (hoi4decisions ed)
    getOpinionModifierScripts = do
        HOI4D ed <- get
        return (hoi4opmodScripts ed)
    getOpinionModifiers = do
        HOI4D ed <- get
        return (hoi4opmods ed)
    getEventTriggers = do
        HOI4D ed <- get
        return (hoi4eventTriggers ed)
    getDecisionTriggers = do
        HOI4D ed <- get
        return (hoi4decisionTriggers ed)
    getOnActionsScripts = do
        HOI4D ed <- get
        return (hoi4onactionsScripts ed)
    getDynamicModifierScripts = do
        HOI4D ed <- get
        return (hoi4dynamicmodifierScripts ed)
    getDynamicModifiers = do
        HOI4D ed <- get
        return (hoi4dynamicmodifiers ed)
    getModifierScripts = do
        HOI4D ed <- get
        return (hoi4modifierScripts ed)
    getModifiers = do
        HOI4D ed <- get
        return (hoi4modifiers ed)
    getNationalFocusScripts = do
        HOI4D ed <- get
        return (hoi4nationalfocusScripts ed)
    getNationalFocus = do
        HOI4D ed <- get
        return (hoi4nationalfocus ed)

    getCountryHistoryScripts = do
        HOI4D ed <- get
        return (hoi4countryHistoryScripts ed)
    getCountryHistory = do
        HOI4D ed <- get
        return (hoi4countryHistory ed)
    getInitialVariables = do
        HOI4D ed <- get
        return (hoi4initialvariables ed)
    getCharacterScripts = do
        HOI4D ed <- get
        return (hoi4characterScripts ed)
    getCharacters = do
        HOI4D ed <- get
        return (hoi4characters ed)
    getCountryLeaderTraitScripts = do
        HOI4D ed <- get
        return (hoi4countryleadertraitScripts ed)
    getCountryLeaderTraits = do
        HOI4D ed <- get
        return (hoi4countryleadertraits ed)
    getUnitLeaderTraitScripts = do
        HOI4D ed <- get
        return (hoi4unitleadertraitScripts ed)
    getUnitLeaderTraits = do
        HOI4D ed <- get
        return (hoi4unitleadertraits ed)
    getTerrainScripts = do
        HOI4D ed <- get
        return (hoi4terrainScripts ed)
    getTerrain = do
        HOI4D ed <- get
        return (hoi4terrain ed)
    getUnitTagScripts = do
        HOI4D ed <- get
        return (hoi4unittagScripts ed)
    getUnitTag = do
        HOI4D ed <- get
        return (hoi4unittag ed)
    getUnitScripts = do
        HOI4D ed <- get
        return (hoi4unitScripts ed)
    getUnit = do
        HOI4D ed <- get
        return (hoi4unit ed)
    getIdeologyScripts = do
        HOI4D ed <- get
        return (hoi4ideologyScripts ed)
    getIdeology = do
        HOI4D ed <- get
        return (hoi4ideology ed)
    getCharToken = do
        HOI4D ed <- get
        return (hoi4chartoken ed)
    getScriptedEffectScripts = do
        HOI4D ed <- get
        return (hoi4scriptedeffectScripts ed)
    getScriptedEffects = do
        HOI4D ed <- get
        return (hoi4scriptedeffects ed)
    getScriptedTriggerScripts = do
        HOI4D ed <- get
        return (hoi4scriptedtriggerScripts ed)
    getScriptedTriggers = do
        HOI4D ed <- get
        return (hoi4scriptedtriggers ed)
    getModifierDefintionScripts = do
        HOI4D ed <- get
        return (hoi4modifierdefinitionScripts ed)
    getModifierDefinitions = do
        HOI4D ed <- get
        return (hoi4modifierdefinitions ed)
    getBopScripts = do
        HOI4D ed <- get
        return (hoi4bopScripts ed)
    getBops = do
        HOI4D ed <- get
        return (hoi4bops ed)
    getTechnologyScripts = do
        HOI4D ed <- get
        return (hoi4techScripts ed)
    getTechnologies = do
        HOI4D ed <- get
        return (hoi4techs ed)
    getBuildingScripts = do
        HOI4D ed <- get
        return (hoi4buildingScripts ed)
    getBuildings = do
        HOI4D ed <- get
        return (hoi4buildings ed)
    getMioScripts = do
        HOI4D ed <- get
        return (hoi4mioScripts ed)
    getMioIncludes = do
        HOI4D ed <- get
        return (hoi4mioincludes ed)
    getMioNames = do
        HOI4D ed <- get
        return (hoi4mionames ed)
    getScriptedLocScripts = do
        HOI4D ed <- get
        return (hoi4scriptedlocScripts ed)
    getScriptedLoc = do
        HOI4D ed <- get
        return (hoi4scriptedloc ed)
    getScriptConstantScripts = do
        HOI4D ed <- get
        return (hoi4scriptconstantScripts ed)
    getScriptConstants = do
        HOI4D ed <- get
        return (hoi4scriptconstants ed)
    getExtraScripts = do
        HOI4D ed <- get
        return (hoi4extraScripts ed)
    getLocKeys = do
        HOI4D ed <- get
        return (hoi4lockeys ed)
    getModKeys = do
        HOI4D ed <- get
        return (hoi4modkeys ed)
    getGameDocs = do
        HOI4D ed <- get
        return (hoi4gamedocs ed)

instance IsGameData (GameData HOI4) where
    getSettings (HOI4D ed) = hoi4settings ed

instance IsGameState (GameState HOI4) where
    currentFile (HOI4S es) = hoi4currentFile es
    modifyCurrentFile cf (HOI4S es) = HOI4S $ es {
            hoi4currentFile = cf
        }
    currentIndent (HOI4S es) = hoi4currentIndent es
    modifyCurrentIndent ci (HOI4S es) = HOI4S $ es {
            hoi4currentIndent = ci
        }

-- | Read all scripts in a directory.
--
-- Return: for each file, its path relative to the game root and the parsed
--         script.
readHOI4Scripts :: forall m. MonadIO m => PPT HOI4 m ()
readHOI4Scripts = do
    settings <- gets getSettings
    let readOneScript :: String -> String -> PPT HOI4 m (String, GenericScript)
        readOneScript category target = do
            content <- liftIO $ readScript settings target
            --traceM (show target)
            when (null content) $
                liftIO $ hPutStrLn stderr $
                    "Warning: " ++ target
                        ++ " contains no scripts - failed parse? Expected feature type "
                        ++ category
            return (target, content)

        readHOI4Script :: String -> PPT HOI4 m (HashMap String GenericScript)
        readHOI4Script category = do
            let sourceSubdir = case category of
                    "ideas" -> "common" </> "ideas"
                    "opinion_modifiers" -> "common" </> "opinion_modifiers"
                    "on_actions" -> "common" </> "on_actions"
                    "dynamic_modifiers" -> "common" </> "dynamic_modifiers"
                    "modifiers" -> "common" </> "modifiers"
                    "decisions" -> "common" </> "decisions"
                    "decisioncats" -> "common" </> "decisions" </> "categories"
                    "national_focus" -> "common" </> "national_focus"
                    "continuous_focus" -> "common" </> "continuous_focus"

                    "country_history" -> "history" </> "countries"
                    "characters" -> "common" </> "characters"
                    "country_leader_trait" -> "common" </> "country_leader"
                    "unit_leader_trait" -> "common" </> "unit_leader"
                    "terrain" -> "common" </> "terrain"
                    "unit_tags" -> "common" </> "unit_tags"
                    "units" -> "common" </> "units"
                    "ideology" -> "common" </> "ideologies"
                    "scripted_localisation" -> "common" </> "scripted_localisation"
                    "scripted_effect" -> "common" </> "scripted_effects"
                    "scripted_trigger" -> "common" </> "scripted_triggers"
                    "modifier_definitions" -> "common" </> "modifier_definitions"
                    "bop" -> "common" </> "bop"
                    "technologies" -> "common" </> "technologies"
                    "buildings" -> "common" </> "buildings"
                    "mio" -> "common" </> "military_industrial_organization" </> "organizations"
                    "script_constants" -> "common" </> "script_constants"
                    "special_projects" -> "common" </> "special_projects" </> "projects"
                    "operations" -> "common" </> "operations"
                    "raids" -> "common" </> "raids"
                    "resistance_compliance_modifiers" -> "common" </> "resistance_compliance_modifiers"
                    "country_tag_aliases" -> "common" </> "country_tag_aliases"
                    "resources" -> "common" </> "resources"
                    _          -> category
                sourceDir = buildPath settings sourceSubdir
            direxist <- liftIO $ doesDirectoryExist sourceDir
            if direxist
            then do
                files <- liftIO (filterM (doesFileExist . buildPath settings . (sourceSubdir </>))
                                    =<< filterM (pure . isExtensionOf ".txt")
                                     =<< getDirectoryContents sourceDir)
                results <- forM files $ \filename -> readOneScript category (sourceSubdir </> filename)
                return $ foldl (flip (uncurry HM.insert)) HM.empty results
            else return $ trace ("WARNING: Unable to find " ++ show sourceDir) HM.empty
    ideasScripts <- readHOI4Script "ideas"
    decisioncats <- readHOI4Script "decisioncats"
    decisions <- readHOI4Script "decisions"
    events <- readHOI4Script "events"
    opinion_modifiers <- readHOI4Script "opinion_modifiers"
    on_actions <- readHOI4Script "on_actions"
    dynamic_modifiers <- readHOI4Script "dynamic_modifiers"
    modifiers <- readHOI4Script "modifiers"
    national_focus <- readHOI4Script "national_focus"

    country_history <- readHOI4Script "country_history"
    characterScripts <- readHOI4Script "characters"
    countryleadertraitScripts <- readHOI4Script "country_leader_trait"
    unitleadertraitScripts <- readHOI4Script "unit_leader_trait"

    terrainScripts <- readHOI4Script "terrain"
    unittagScripts <- readHOI4Script "unit_tags"
    unitScripts <- readHOI4Script "units"
    ideologyScripts <- readHOI4Script "ideology"

    scripted_localisation <- readHOI4Script "scripted_localisation"
    scripted_effects <- readHOI4Script "scripted_effect"
    scripted_triggers <- readHOI4Script "scripted_trigger"

    moddefs <- readHOI4Script "modifier_definitions"
    bopscript <- readHOI4Script "bop"
    techscript <- readHOI4Script "technologies"
    buildingscript <- readHOI4Script "buildings"
    mioscript <- readHOI4Script "mio"
    constantscript <- readHOI4Script "script_constants"
    -- Read only to be searched: the first four for fired events and activated
    -- decisions, the tag aliases to be checked against the hand-kept table, and
    -- the continuous focuses to be listed with the rest of the focuses in the
    -- wiki's lookup modules, and the resources for their names, each of which
    -- is a trigger.
    extrascripts <- HM.fromList <$> forM
        ["special_projects", "operations", "raids", "resistance_compliance_modifiers"
        ,"country_tag_aliases", "continuous_focus", "resources"]
        (\cat -> (,) cat <$> readHOI4Script cat)
    lockeys <- gets (gameL10nKeys . getSettings)
    gamedocs <- liftIO $ readGameDocs settings

    modify $ \(HOI4D s) -> HOI4D $ s {
            hoi4ideaScripts = ideasScripts
        ,   hoi4decisioncatScripts = decisioncats
        ,   hoi4decisionScripts = decisions
        ,   hoi4eventScripts = events
        ,   hoi4opmodScripts = opinion_modifiers
        ,   hoi4onactionsScripts = on_actions
        ,   hoi4dynamicmodifierScripts = dynamic_modifiers
        ,   hoi4modifierScripts = modifiers
        ,   hoi4countryHistoryScripts = country_history

        ,   hoi4nationalfocusScripts = national_focus
        ,   hoi4characterScripts = characterScripts
        ,   hoi4countryleadertraitScripts = countryleadertraitScripts
        ,   hoi4unitleadertraitScripts = unitleadertraitScripts

        ,   hoi4terrainScripts = terrainScripts
        ,   hoi4unittagScripts = unittagScripts
        ,   hoi4unitScripts = unitScripts
        ,   hoi4ideologyScripts = ideologyScripts

        ,   hoi4scriptedeffectScripts = scripted_effects
        ,   hoi4scriptedtriggerScripts = scripted_triggers

        ,   hoi4modifierdefinitionScripts = moddefs

        ,   hoi4bopScripts = bopscript
        ,   hoi4techScripts = techscript
        ,   hoi4buildingScripts = buildingscript
        ,   hoi4mioScripts = mioscript
        ,   hoi4scriptedlocScripts = scripted_localisation
        ,   hoi4scriptconstantScripts = constantscript
        ,   hoi4extraScripts = extrascripts
        ,   hoi4lockeys = lockeys
        ,   hoi4gamedocs = gamedocs
        }


-- | Check the game's country tag aliases against the hand-kept display table
-- ('HOI4.WikiTables.tagAliases'). An alias the table does not know would print
-- as a bare tag wherever the script names it as a country, and a table entry
-- the game no longer defines means the game's file moved on while the table
-- did not; both get a warning so a version bump surfaces them.
checkTagAliases :: Monad m => GenericScript -> PPT HOI4 m ()
checkTagAliases scr = do
    let defined = [ (tag, stmt) | stmt@[pdx| $tag = %_ |] <- scr ]
    forM_ defined $ \(tag, stmt) ->
        unless (HM.member tag tagAliases) $
            warnM (UnknownSection "country tag aliases (add the tag to tagAliases in HOI4.WikiTables)" stmt)
    forM_ (HM.keys tagAliases) $ \alias ->
        unless (alias `elem` map fst defined) $
            warnM (StaleEntry "tagAliases (HOI4.WikiTables)" alias)

-- | Check the game's buildings against the hand-kept icon table
-- ('HOI4.WikiTables.buildingIconTable'). The wiki's icon template knows each
-- building by a term of its own, and a building the table says nothing about
-- is shown under its script name. The template knows a few of those -- the
-- one-word names, "dam" or "infrastructure" -- but a name with an underscore
-- in it is certainly not one, so such a building gets a warning and surfaces
-- on a version bump. A table entry for a building the game no longer defines
-- gets one as well. The landmarks all share one icon and need no entry.
checkBuildingIcons :: Monad m => HashMap Text HOI4Building -> PPT HOI4 m ()
checkBuildingIcons blds = do
    forM_ (HM.keys blds) $ \bld ->
        unless (HM.member bld buildingIconTable || isLandmark bld || not ("_" `T.isInfixOf` bld)) $
            warnM (MissingEntry "buildingIconTable (HOI4.WikiTables)" bld)
    forM_ (HM.keys buildingIconTable) $ \bld ->
        unless (HM.member bld blds) $
            warnM (StaleEntry "buildingIconTable (HOI4.WikiTables)" bld)

-- | Check the game-text table ('HOI4.GameTextTable.gameTextTable') and the
-- records of what our own messages were worded after
-- ('HOI4.GameTextCitations.citations') against the localization the game
-- ships. Each was written against the game's text as it stood then, so a key
-- the game renames, a placeholder its text stops naming, a word shown as an
-- icon it stops saying, and a text of the game's that we overrode or copied
-- and that now reads differently each get a warning, and a version bump
-- surfaces them. So does a kind of idea in use that the game has words of its
-- own for and the table leaves out.
checkGameText :: Monad m => HashMap Text HOI4Idea -> HashMap Text HOI4Advisor -> PPT HOI4 m ()
checkGameText ideas advisors = do
    forM_ (HM.toList gameTextTable) $ \(stmt, e) ->
        forM_ (wordingSentences (gtWording e)) (checkSentence stmt)
    -- The game words having an idea by the category it is filed under, or the
    -- slot an advisor fills. One the table does not list is written with the
    -- words for any other, which is only right where the game has none.
    let slotsInUse = HM.keys . HM.fromList $
            [ (T.toUpper slot, ())
            | slot <- map id_category (HM.elems ideas) ++ map adv_advisor_slot (HM.elems advisors)
            , not (T.null slot) ]
    forM_ slotsInUse $ \slot ->
        unless (slot `elem` ideaSlots) $ do
            worded <- isJust <$> getGameL10nRaw ("TRIGGER_HAS_IDEA_" <> slot)
            when worded $
                warnM (MissingEntry entryTable ("has_idea: TRIGGER_HAS_IDEA_" <> slot))
    forM_ citations $ \citation -> forM_ (ciKeys citation) $ \key -> do
        mtext <- getGameL10nRaw key
        let what = T.pack (nameBase (ciMessage citation)) <> ": " <> key
        case (mtext, ciRelation citation) of
            (Nothing, _) -> warnM (StaleEntry citationTable what)
            (Just text, SameWords recorded)
                | text /= recorded -> warnM (ChangedEntry citationTable what)
            (Just text, Reworded recorded _)
                | text /= recorded -> warnM (ChangedEntry citationTable what)
            _ -> return ()
    where
        entryTable = "gameTextTable (HOI4.GameTextTable)"
        citationTable = "citations (HOI4.GameTextCitations)"
        checkSentence stmt s = do
            mgame <- getGameL10nRaw (sKey s)
            let what = stmt <> ": " <> sKey s
            case mgame of
                -- A key the game has no text for, whose text is ours.
                Nothing | Just fix <- sFix s, T.null (oGameText fix) -> return ()
                Nothing -> warnM (StaleEntry entryTable what)
                Just gameText -> do
                    forM_ (sFix s) $ \fix ->
                        unless (oGameText fix == gameText) $
                            warnM (ChangedEntry entryTable what)
                    let text = maybe gameText oText (sFix s)
                        named = placeholderNames text
                        filled = map fst (sBinds s) ++ map fst (sParts s)
                    forM_ filled $ \name ->
                        unless (name `elem` named) $
                            warnM (StaleEntry entryTable (what <> " has no $" <> name <> "$"))
                    -- A placeholder nothing is bound to is left empty, unless it
                    -- is the flag mark or names another key to be looked up.
                    forM_ named $ \name ->
                        unless (name `elem` filled || name == "TAG") $ do
                            isKey <- isJust <$> getGameL10nRaw name
                            unless isKey $
                                warnM (MissingEntry entryTable (what <> " leaves $" <> name <> "$ unfilled"))
                    -- A word shown as an icon may be in the text of a part.
                    whole <- fromMaybe text <$> composedText getGameL10nRaw s
                    forM_ (sIcons s) $ \(word, _) ->
                        unless (T.toCaseFold word `T.isInfixOf` T.toCaseFold whole) $
                            warnM (StaleEntry entryTable (what <> " no longer says \"" <> word <> "\""))
            -- Each part is checked as a sentence of its own.
            forM_ (sParts s) (checkSentence stmt . snd)

-- | Interpret the script ASTs as usable data.
parseHOI4Scripts :: Monad m => PPT HOI4 m ()
parseHOI4Scripts = do
    -- The country history has to be read and stored before anything else, since
    -- it says which party rules each country at the start of the game and so
    -- which of its several names the game calls it by. Every localization
    -- lookup from here on asks for that name (see "HOI4.Localization"), and a
    -- parser that stored its text before the history was in hand would have
    -- stored it under the wrong one.
    (countryHistory, initialVariables) <- parseHOI4CountryHistory =<< getCountryHistoryScripts
    scriptedLoc <- parseHOI4ScriptedLoc =<< getScriptedLocScripts
    modify $ \(HOI4D s) -> HOI4D $
            s { hoi4countryHistory = countryHistory
            ,   hoi4initialvariables = initialVariables
            ,   hoi4scriptedloc = scriptedLoc
            }

    -- Need idea groups and modifiers before everything else
    ideas <- parseHOI4Ideas =<< getIdeaScripts
    opinionModifiers <- parseHOI4OpinionModifiers =<< getOpinionModifierScripts
    dynamicModifiers <- parseHOI4DynamicModifiers =<< getDynamicModifierScripts
    modifiers <- parseHOI4Modifiers =<< getModifierScripts
    decisioncats <- parseHOI4Decisioncats =<< getDecisioncatScripts
    decisions <- parseHOI4Decisions =<< getDecisionScripts
    events <- parseHOI4Events =<< getEventScripts
    on_actions <- getOnActionsScripts
    nationalFocus <- parseHOI4NationalFocuses =<< getNationalFocusScripts

    (characters, chartoken) <- parseHOI4Characters =<< getCharacterScripts
    countryleadertraits <- parseHOI4CountryLeaderTraits =<< getCountryLeaderTraitScripts
    unitleadertraits <- parseHOI4UnitLeaderTraits =<< getUnitLeaderTraitScripts
    terrain <- parseHOI4Terrain =<< getTerrainScripts
    unittag <- parseHOI4UnitTags =<< getUnitTagScripts
    unit <- parseHOI4Units =<< getUnitScripts
    ideology <- parseHOI4Ideology =<< getIdeologyScripts
    scriptedeffects <- parseHOI4Effects =<< getScriptedEffectScripts
    scriptedtriggers <- parseHOI4Triggers =<< getScriptedTriggerScripts
    moddef <- parseHOI4ModifierDefinitions =<< getModifierDefintionScripts
    bops <- parseHOI4BopRanges =<< getBopScripts
    techspathed <- parseHOI4TechnologiesPath =<< getTechnologyScripts
    buildings <- parseHOI4Buildings =<< getBuildingScripts
    checkBuildingIcons buildings
    (mionames, mioincludes) <- parseHOI4MioNames =<< getMioScripts
    constants <- parseHOI4ScriptConstants =<< getScriptConstantScripts
    modkeys <- parseHOI4LocKeys =<< getLocKeys

    extraScripts <- getExtraScripts
    let extra cat = concat (HM.elems (HM.lookupDefault HM.empty cat extraScripts))
    checkTagAliases (extra "country_tag_aliases")
    checkGameText ideas chartoken
    checkHandlerTables
    let te1 = findTriggeredEventsInEvents HM.empty (HM.elems events)
        te2 = findTriggeredEventsInDecisions te1 (HM.elems decisions)
        te3 = findTriggeredEventsInOnActions te2 (concat (HM.elems on_actions))
        te4 = findTriggeredEventsInNationalFocus te3 (HM.elems nationalFocus)
        te5 = findTriggeredEventsInIdeas te4 (HM.elems ideas)
        te6 = findTriggeredEventsInCharacters te5 (HM.elems chartoken)
        te7 = findTriggeredEventsInScriptedEffects te6 (HM.elems scriptedeffects)
        te8 = findTriggeredEventsInBops te7 (HM.elems bops)
        te9 = findTriggeredEventsInGenericScripts HOI4SrcSpecialProject te8 (extra "special_projects")
        te10 = findTriggeredEventsInGenericScripts HOI4SrcOperation te9 (extra "operations")
        te11 = findTriggeredEventsInGenericScripts HOI4SrcRaid te10 (extra "raids")
        te12 = findTriggeredEventsInGenericScripts HOI4SrcComplianceMod te11 (extra "resistance_compliance_modifiers")
    let td1 = findActivatedDecisionsInEvents HM.empty (HM.elems events)
        td2 = findActivatedDecisionsInDecisions td1 (HM.elems decisions)
        td3 = findActivatedDecisionsInOnActions td2 (concat (HM.elems on_actions))
        td4 = findActivatedDecisionsInNationalFocus td3 (HM.elems nationalFocus)
        td5 = findActivatedDecisionsInIdeas td4 (HM.elems ideas)
        td6 = findActivatedDecisionsInCharacters td5 (HM.elems chartoken)
        td7 = findActivatedDecisionsInScriptedEffects td6 (HM.elems scriptedeffects)
        td8 = findActivatedDecisionsInBops td7 (HM.elems bops)
        td9 = findActivatedDecisionsInGenericScripts HOI4SrcSpecialProject td8 (extra "special_projects")
        td10 = findActivatedDecisionsInGenericScripts HOI4SrcOperation td9 (extra "operations")
        td11 = findActivatedDecisionsInGenericScripts HOI4SrcRaid td10 (extra "raids")
        td12 = findActivatedDecisionsInGenericScripts HOI4SrcComplianceMod td11 (extra "resistance_compliance_modifiers")
    modify $ \(HOI4D s) -> HOI4D $
            s { hoi4events = events
            ,   hoi4decisioncats = decisioncats
            ,   hoi4decisions = decisions
            ,   hoi4ideas = ideas
            ,   hoi4opmods = opinionModifiers
            ,   hoi4nationalfocus = nationalFocus
            ,   hoi4eventTriggers = te12
            ,   hoi4decisionTriggers = td12
            ,   hoi4dynamicmodifiers = dynamicModifiers
            ,   hoi4modifiers = modifiers

            ,   hoi4characters = characters
            ,   hoi4countryleadertraits = countryleadertraits
            ,   hoi4unitleadertraits = unitleadertraits
            ,   hoi4chartoken = chartoken

            ,   hoi4terrain = terrain
            ,   hoi4unittag = unittag
            ,   hoi4unit = unit
            ,   hoi4ideology = ideology

            ,   hoi4scriptedeffects = scriptedeffects
            ,   hoi4scriptedtriggers = scriptedtriggers

            ,   hoi4modifierdefinitions = moddef
            ,   hoi4bops = bops
            ,   hoi4techs = techspathed
            ,   hoi4buildings = buildings
            ,   hoi4mionames = mionames
            ,   hoi4mioincludes = mioincludes
            ,   hoi4scriptconstants = constants
            ,   hoi4modkeys = modkeys
            -- The message renderer cannot see the game data, only the
            -- settings, and it has to know the buildings by name.
            ,   hoi4settings = (hoi4settings s) { gameBuildingKeys = HM.keys buildings }
            }

-- | Output the game data as wiki text.
writeHOI4Scripts :: (HOI4Info g, MonadIO m) => PPT g m ()
writeHOI4Scripts = do
--        liftIO $ putStrLn "Writing ideas."
--        writeHOI4Ideas
        liftIO $ putStrLn "Writing events."
        writeHOI4Events
        liftIO $ putStrLn "Writing decision categories."
        writeHOI4DecisionCats
        liftIO $ putStrLn "Writing decisions."
        writeHOI4Decisions
        liftIO $ putStrLn "Writing national focuses."
        writeHOI4NationalFocuses
        liftIO $ putStrLn "Writing focus modules."
        writeHOI4FocusModules
        liftIO $ putStrLn "Writing technologies."
        writeHOI4Technologies
        liftIO $ putStrLn "Writing opinion modifiers."
        writeHOI4OpinionModifiers
        liftIO $ putStrLn "Writing dynamic modifiers."
        writeHOI4DynamicModifiers
        writeHOI4Coverage
