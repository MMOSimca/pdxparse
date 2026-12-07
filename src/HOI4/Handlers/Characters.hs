{-|
Module      : HOI4.Handlers.Characters
Description : Characters and their traits

Handlers for characters' roles as leaders, advisors, generals and
admirals, their names, and the traits they carry.
-}
module HOI4.Handlers.Characters (
        addRandomTrait
    ,   generateScientistCharacter
    ,   setCharacterName
    ,   withCharacter
    ,   tabledCharacter
    ,   addAdvisorRole
    ,   addLeaderRole
    ,   createLeader
    ,   promoteCharacter
    ,   setCanBeFiredInAdvisorRole
    ,   swapLeaderTrait
    ,   getLeaderTraits
    ,   getUnitTraits
    ,   partyIcon
    ,   showUnitLeader
    ,   characterListTooltip
    ,   canBeCountryLeader
    ) where

import Data.Foldable (fold)
import qualified Data.HashMap.Strict as HM
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (italicText, typewriterText)
import ParseWarnings (ParseWarning (..), warn)
import QQ -- everything
import SettingsTypes (concatMapM, LocArg (..))
import StatementUtils -- everything

import {-# SOURCE #-} HOI4.Common (ppMany)
import HOI4.GameTextTable (Slot (..))
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.GameText (facts, gameSentence, ownOr, ownOrScript)
import HOI4.Handlers.Core (bareAtom, getbaretraits, relativeClause, msgToPP, plainLine, preStatement, underLast)
import HOI4.Handlers.Generic (parseTA, TextAtom (..), withBool, tabledLookupAtom, withLookupAtom)
import HOI4.Handlers.Politics (partyIconOf)
import HOI4.Handlers.Modifiers (handleEquipmentBonus, handleModifier, handleResearchBonus, handleTargetedModifier, modifierMSG, sortmods)

-----------------------------------
-- handler for add_random_trait  --
-----------------------------------

addRandomTrait :: forall m. Monad m => StatementHandler m
addRandomTrait stmt@[pdx| %_ = @scr |] = do
    locs <- traverse getGameL10n (mapMaybe bareAtom scr)
    if null locs
        then preStatement stmt
        else ownOrScript stmt (facts [(SlotName, LocWiki (T.intercalate ", " (map italicText locs)))]) Nothing
addRandomTrait stmt = preStatement stmt

----------------------------------------
-- handler for set_country_leader_name --
----------------------------------------

------------------------------------------------
-- handler for generate_scientist_character   --
------------------------------------------------

-- | Hires a scientist the game makes up on the spot. What they are good at is
-- the whole of what the country gains; the portrait and the gender they are
-- drawn with are not.
generateScientistCharacter :: forall m. Monad m => StatementHandler m
generateScientistCharacter [pdx| %_ = @scr |] = do
    let (mtraits, rest) = extractStmt (matchLhsText "traits") scr
        (mskills, _) = extractStmt (matchLhsText "skills") rest
    traitlocs <- case mtraits of
        Just [pdx| %_ = @trts |] -> traverse getGameL10n (mapMaybe bareAtom trts)
        _ -> return []
    header <- msgToPP $ MsgGenerateScientistCharacter
        (T.intercalate ", " (map italicText traitlocs))
    skillmsgs <- case mskills of
        Just [pdx| %_ = @skls |] -> concat <$> traverse skillMsg skls
        _ -> return []
    return $ underLast header skillmsgs
    where
        skillMsg :: GenericStatement -> PPT m Lines
        skillMsg [pdx| $spec = !lvl |] = do
            specloc <- getGameL10n spec
            msgToPP $ MsgScientistSkill specloc lvl
        skillMsg stmt = preStatement stmt
generateScientistCharacter stmt = preStatement stmt

----------------
-- characters --
----------------

setCharacterName :: forall m. Monad m => StatementHandler m
setCharacterName stmt@[pdx| %_ = ?txt |] = do
    nameloc <- getGameL10n txt
    ownOrScript stmt (facts [(SlotName, LocText nameloc)]) Nothing
setCharacterName stmt@[pdx| %_ = @scr |] = case scr of
    [[pdx| $who = $name |]] -> do
        whochar <- getCharacterName who
        nameloc <- getGameL10n name
        ownOrScript stmt (facts [(SlotCharacter, LocText whochar), (SlotName, LocText nameloc)]) Nothing
    _ -> preStatement stmt
setCharacterName stmt = preStatement stmt

withCharacter :: Monad m => (Text -> ScriptMessage) -> StatementHandler m
withCharacter = withLookupAtom getCharacterName

-- | As 'withCharacter', for a statement the game-text table words. The game
-- picks the name out in colour, which a name put in the wiki's way is not, so
-- it goes in already in bold.
tabledCharacter :: Monad m => StatementHandler m
tabledCharacter = tabledLookupAtom (fmap (\name -> "'''" <> name <> "'''") . getCharacterName)

addAdvisorRole :: Monad m => StatementHandler m
addAdvisorRole stmt@[pdx| %_ = @scr |] = do
        let (name, rest) = extractStmt (matchLhsText "character") scr
            (advisor, rest') = extractStmt (matchLhsText "advisor") rest
            (activate, _) = extractStmt (matchLhsText "activate") rest'
        activate <- maybe (return False) (\case
            [pdx| %_ = yes |] -> return True
            _-> return False) activate
        nameloc <- case name of
            Just [pdx| character = $id |] -> getCharacterName id
            _ -> return ""
        case advisor of
            Just advisorj -> do
                (slotloc, traitmsg) <- parseAdvisor advisorj
                let values = [ (SlotField "slot", LocText slotloc) ]
                        ++ [ (SlotField "character", LocText nameloc) | not (T.null nameloc) ]
                        ++ [ (SlotField "activate", LocText "") | activate ]
                    own = do
                        basemsg <- msgToPP $ MsgAddAdvisorRole nameloc slotloc
                        if activate
                            then (underLast basemsg traitmsg ++) <$> msgToPP MsgAndIsHired
                            else return (underLast basemsg traitmsg)
                tabled <- gameSentence stmt (facts values)
                maybe own (\said -> return (underLast said traitmsg)) tabled
            _-> preStatement stmt
addAdvisorRole stmt = preStatement stmt

parseAdvisor :: Monad m =>
    GenericStatement -> PPT m (Text, [Line])
parseAdvisor stmt@[pdx| %_ = @scr |] = do
    let (slot, rest) = extractStmt (matchLhsText "slot") scr
        (traits, modrest) = extractStmt (matchLhsText "traits") rest
        (modifier, bonusrest) = extractStmt (matchLhsText "modifier") modrest
        (resbonus, _) = extractStmt (matchLhsText "research_bonus") bonusrest
    modmsg <- maybe (return []) handleModifier modifier
    resmsg <- maybe (return []) handleResearchBonus resbonus
    traitmsg <- case traits of
        Just [pdx| %_ = @arr |] -> do
            let traitbare = mapMaybe getbaretraits arr
            concatMapM getLeaderTraits traitbare
        _-> return []
    slotloc <- maybe (return "") (\case
        [pdx| %_ = $slottype|] -> getGameL10n slottype
        _->return "<!-- Check Script -->") slot

    return (slotloc, traitmsg ++ modmsg ++ resmsg)
parseAdvisor stmt = return ("<!-- Check Script -->", [])

-- | The party a character is written to lead or belong to, as the wiki's icon
-- for it. Script writes the sub-ideology a leader is filed under -- despotism,
-- leninism -- and the party is named for the ideology that belongs to.
partyIcon :: Monad m => Text -> PPT m Text
partyIcon subideo = do
    subideos <- getIdeology
    maybe (return "<!-- Check Script -->") partyIconOf (HM.lookup subideo subideos)

-- | The party the character the script has scoped to is written to lead, or
-- nothing where the script is not about a character or their entry names no
-- party.
scopeParty :: Monad m => PPT m (Maybe Text)
scopeParty = do
    chas <- getCharacters
    inscope <- getCurrentCharacter
    let msub = cha_leader_ideology =<< (flip lookupCharacter chas =<< inscope)
    traverse partyIcon msub

addLeaderRole :: Monad m => StatementHandler m
addLeaderRole stmt@[pdx| %_ = @scr |] = do
        let (name, rest) = extractStmt (matchLhsText "character") scr
            (leader, rest') = extractStmt (matchLhsText "country_leader") rest
            (promote, _) = extractStmt (matchLhsText "promote_leader") rest'
        promoted <- maybe (return False) (\case
            [pdx| %_ = yes |] -> return True
            _-> return False) promote
        nameloc <- case name of
            Just [pdx| character = $id |] -> getCharacterName id
            _ -> return ""
        case leader of
            Just leaderj -> do
                (ideoloc, traitmsg) <- parseLeader leaderj
                let values = [ (SlotField "ideology", LocWiki ideoloc) ]
                        ++ [ (SlotField "character", LocText nameloc) | not (T.null nameloc) ]
                        ++ [ (SlotField "promote_leader", LocText "") | promoted ]
                basemsg <- ownOr stmt (facts values) $ if promoted
                    then MsgAddCountryLeaderRolePromoted nameloc ideoloc
                    else MsgAddCountryLeaderRole nameloc ideoloc
                return $ underLast basemsg traitmsg
            _-> preStatement stmt
addLeaderRole stmt = preStatement stmt

parseLeader :: Monad m =>
    GenericStatement -> PPT m (Text, [Line])
parseLeader stmt@[pdx| %_ = @scr |] = do
    let (ideo, rest) = extractStmt (matchLhsText "ideology") scr
        (traits, _) = extractStmt (matchLhsText "traits") rest
    traitmsg <- case traits of
        Just [pdx| %_ = @arr |] -> do
            let traitbare = mapMaybe getbaretraits arr
            concatMapM ppHt traitbare
        _-> return []
    ideoloc <- maybe (return "") (\case
        [pdx| %_ = $ideotype|] -> partyIcon ideotype
        _->return "<!-- Check Script -->") ideo
    return (ideoloc, traitmsg)
parseLeader stmt = return ("<!-- Check Script -->", [])

createLeader :: Monad m => StatementHandler m
createLeader stmt@[pdx| %_ = @scr |] = do
        let (name, _) = extractStmt (matchLhsText "name") scr
        nameloc <- case name of
            Just [pdx| %_ = ?id |] -> getCharacterName id
            _ -> return ""
        (ideoloc, traitmsg) <- parseLeader stmt
        return [Line (MsgAddCountryLeaderRole nameloc ideoloc) traitmsg]
createLeader stmt = preStatement stmt

promoteCharacter :: Monad m => StatementHandler m
promoteCharacter stmt@[pdx| %_ = @scr |] =
    ppPC (parseTA "character" "ideology" scr)
    where
        ppPC ta = case (ta_what ta, ta_atom ta) of
            (Just what, Just atom) -> promomessage what atom stmt
            (_, Just atom) -> promomessage "" atom stmt
            -- The block may name only the character, leaving the party to be
            -- the one their own entry writes them for, the same as when script
            -- names them on the right of the statement itself.
            (Just what, _) -> promomessage what "" stmt
            _ -> preStatement stmt
promoteCharacter stmt@[pdx| %_ = $txt |]
    -- The character is whoever the script has scoped to, who the scope names
    -- already, so the line says only what becomes of them.
    | txt == "yes" = do
        mparty <- scopeParty
        maybe (ownOr stmt (facts []) (MsgPromoteCharacter "")) (msgToPP . MsgAddCountryLeaderRolePromoted "") mparty
    | otherwise = do
        chas <- getCharacters
        subideos <- getIdeology
        case HM.lookup txt subideos of
            Just ideo -> promomessage "" txt stmt
            _-> case lookupCharacter txt chas of
                Just ccha -> promomessage txt "" stmt
                _-> preStatement stmt
promoteCharacter stmt = preStatement stmt

promomessage :: Monad m => Text
    -> Text-> StatementHandler m
promomessage what atom stmt = do
    chas <- getCharacters
    let mcha = lookupCharacter what chas
    -- The party the character comes to lead: the one the statement names, or
    -- failing that the one their own entry writes them for.
    party <- case (atom, cha_leader_ideology =<< mcha) of
        (a, _) | not (T.null a) -> partyIcon a
        (_, Just own) -> partyIcon own
        _ -> return ""
    case mcha of
        Just ccha -> do
            let nameloc = cha_loc_name ccha
            traitmsg <- case cha_leader_traits ccha of
                Just trts -> do
                    concatMapM ppHt trts
                _-> return []
            basemsg <- if T.null party
                then ownOr stmt (facts [(SlotName, LocText nameloc)]) (MsgPromoteCharacter nameloc)
                else msgToPP $ MsgAddCountryLeaderRolePromoted nameloc party
            return $ underLast basemsg traitmsg
        -- The character may be named through an event target or a variable,
        -- where there is no entry to look their name up in; the name the script
        -- itself uses is then all there is to call them by.
        _-> let nameloc = if T.null what then "" else typewriterText what
            in if T.null party
                then ownOr stmt (facts [ (SlotName, LocWiki nameloc) | not (T.null nameloc) ]) (MsgPromoteCharacter nameloc)
                else msgToPP $ MsgAddCountryLeaderRolePromoted nameloc party

ppHt :: Monad m => Text -> PPT m Lines
ppHt trait = do
    traitloc <- Doc.oneLine <$> getGameL10n trait
    traitmsg <- getLeaderTraits trait
    return [plainLine ("'''" <> traitloc <> "'''") traitmsg]

-------------------------------
-- Handlers for advisor posts --
-------------------------------

-- | Handler for @set_can_be_fired_in_advisor_role@, which decides whether the
-- player may dismiss someone from a post they hold. Script may leave the
-- character out, meaning whoever the surrounding scope is about, and may leave
-- the slot out, meaning every post they hold.
setCanBeFiredInAdvisorRole :: forall m. Monad m => StatementHandler m
setCanBeFiredInAdvisorRole stmt@[pdx| %_ = @scr |] =
    case foldl' addLine (Nothing, Nothing, Nothing) scr of
        (mchar, mslot, Just value) -> do
            who <- traverse advisorName mchar
            slot <- traverse getGameL10n mslot
            ownOrScript stmt (facts (
                    [ (SlotCharacter, LocText w) | Just w <- [who] ]
                    ++ [ (SlotField "slot", LocText sl) | Just sl <- [slot] ]
                    ++ [ (SlotOption, LocText (if value then "yes" else "no")) ])) Nothing
        _ -> preStatement stmt
    where
        addLine (mchar, mslot, value) [pdx| character = $char |] = (Just char, mslot, value)
        addLine (mchar, mslot, value) [pdx| slot = $slot |] = (mchar, Just slot, value)
        addLine (mchar, mslot, value) [pdx| value = yes |] = (mchar, mslot, Just True)
        addLine (mchar, mslot, value) [pdx| value = no |] = (mchar, mslot, Just False)
        addLine acc stmt = warn (UnknownSection "set_can_be_fired_in_advisor_role" stmt) acc
setCanBeFiredInAdvisorRole stmt = preStatement stmt

------------
-- traits --
------------
data SwapTrait = SwapTrait
    { st_add :: Text
    , st_remove :: Text
    }

newST :: SwapTrait
newST = SwapTrait undefined undefined

swapLeaderTrait ::  Monad m => GenericStatement -> PPT m Lines
swapLeaderTrait stmt@[pdx| %_ = @scr |] =
    ppST (foldl' addLine newST scr)

    where
        addLine st [pdx| add = $txt |] = st { st_add = txt }
        addLine st [pdx| remove = $txt |] = st { st_remove = txt }
        addLine st [pdx| ideology = %_ |] = st -- restricts the swap to a leader of this ideology
        addLine st stmt = warn (UnknownSection "swapTrait" stmt) st
        ppST st = do
            traitaddloc <- getGameL10n (st_add st)
            traitremoveloc <- getGameL10n (st_remove st)
            let same = traitaddloc == traitremoveloc
            traitmsg' <- getLeaderTraits (st_add st)
            let traitmsg = [plainLine ("'''" <> traitaddloc <> "'''") traitmsg']
            let values = [ (SlotField "remove", LocText traitremoveloc), (SlotField "add", LocText traitaddloc) ]
                    ++ [ (SlotField "same", LocText "") | same ]
            baseMsg <- ownOr stmt (facts values) $ if same
                then MsgModifyCountryLeaderTrait
                else MsgReplaceCountryLeaderTrait traitremoveloc
            return $ underLast baseMsg traitmsg
swapLeaderTrait stmt = preStatement stmt

getLeaderTraits :: Monad m => Text -> PPT m Lines
getLeaderTraits trait = do
    traits <- getCountryLeaderTraits
    case HM.lookup trait traits of
        Just clt-> do
            mod <- maybe (return []) (\ml -> fmap fold $ traverse (modifierMSG False "") =<< sortmod ml) (clt_modifier clt)
            equipmod <- maybe (return []) handleEquipmentBonus (clt_equipment_bonus clt)
            tarmod <- maybe (return []) (concatMapM handleTargetedModifier) (clt_targeted_modifier clt)
            hidmod <- maybe (return []) handleModifier (clt_hidden_modifier clt)
            return ( mod ++ hidmod ++ tarmod ++ equipmod )
        Nothing -> getUnitTraits trait
    where
        sortmod scr = sortmods scr =<< getModKeys

-- | How much faster the character earns experience towards other traits while
-- they hold this one. What stands on the left of each line is a trait of the
-- game's own rather than a modifier.
traitXpFactor :: forall m. Monad m => StatementHandler m
traitXpFactor [pdx| %_ = @scr |] = concat <$> traverse ppXp scr
    where
        ppXp :: GenericStatement -> PPT m Lines
        ppXp [pdx| $trait = !factor |] = do
            traitloc <- getGameL10n trait
            msgToPP $ MsgTraitXpFactor traitloc factor
        ppXp stmt = preStatement stmt
traitXpFactor stmt = preStatement stmt

getUnitTraits :: Monad m => Text-> PPT m Lines
getUnitTraits trait = do
    traits <- getUnitLeaderTraits
    case HM.lookup trait traits of
        Just ult-> do
            attack <- maybe (return []) (msgToPP . MsgAddSkill "Attack") (ult_attack_skill ult)
            defense <- maybe (return []) (msgToPP . MsgAddSkill "Defense") (ult_defense_skill ult)
            planning <- maybe (return []) (msgToPP . MsgAddSkill "Planning") (ult_planning_skill ult)
            logistics <- maybe (return []) (msgToPP . MsgAddSkill "Logistics") (ult_logistics_skill ult)
            maneuvering <- maybe (return []) (msgToPP . MsgAddSkill "Maneuvering") (ult_maneuvering_skill ult)
            coordination <- maybe (return []) (msgToPP . MsgAddSkill "Coordination") (ult_coordination_skill ult)
            let skillmsg = attack ++ defense ++ planning ++ logistics ++ maneuvering ++ coordination
                mod = getscript (ult_modifier ult)
                nsmod = getscript (ult_non_shared_modifier ult)
                ccmod = getscript (ult_corps_commander_modifier ult)
                fmmod = getscript (ult_field_marshal_modifier ult)
            trtxp <- maybe (return []) traitXpFactor (ult_trait_xp_factor ult)
            mods <- do
                let mods' = mod ++ nsmod ++ ccmod ++ fmmod
                keys <- getModKeys
                sm <- sortmods mods' keys
                fold <$> traverse (modifierMSG False "") sm
            sumod <- maybe (return []) handleEquipmentBonus (ult_sub_unit_modifiers ult)

            return (trtxp ++ mods ++ sumod ++ skillmsg)
        Nothing -> return []
    where
        getscript stmt = case stmt of
            Just [pdx| %_ = @scr|] -> scr
            _ -> []

-- | Handler for @show_unit_leaders_tooltip@, which names a commander in a
-- tooltip. Script uses it to show what a @hidden_effect@ next to it just did, so
-- the commander's name is all there is to say.
showUnitLeader :: Monad m => StatementHandler m
showUnitLeader [pdx| %_ = ?token |] = do
    nameloc <- getCharacterName token
    role <- getCharacterRole token
    msgToPP (MsgShowUnitLeader (Doc.oneLine nameloc) token role)
showUnitLeader stmt = preStatement stmt

-- | Handler for @character_list_tooltip@, which names in a tooltip every
-- character the conditions inside it pick out. Nothing but those conditions is
-- ever written in the block, so they go on the line rather than under it.
characterListTooltip :: Monad m => StatementHandler m
characterListTooltip stmt@[pdx| %_ = @scr |] = do
    let (mlimit, rest) = extractStmt (matchLhsText "limit") scr
        (mamount, _) = extractStmt (matchLhsText "random_select_amount") rest
        amount = case mamount of
            Just [pdx| %_ = !num |] -> T.pack (show (round (num :: Double) :: Int))
            _ -> ""
    mclause <- maybe (return Nothing) relativeClause mlimit
    case mclause of
        Just clause -> msgToPP (MsgCharacterListTooltip amount clause)
        Nothing -> do
            script_pp'd <- ppMany scr
            return [Line (MsgCharacterListTooltip amount "") script_pp'd]
characterListTooltip stmt = preStatement stmt

-- | Handler for @can_be_country_leader@, which asks whether a character is fit
-- to lead the country. The character is the one in scope, or named outright.
canBeCountryLeader :: Monad m => StatementHandler m
canBeCountryLeader stmt@[pdx| %_ = yes |] = withBool MsgCanBeCountryLeader stmt
canBeCountryLeader stmt@[pdx| %_ = no |] = withBool MsgCanBeCountryLeader stmt
canBeCountryLeader stmt = withCharacter MsgCanBeCountryLeaderChar stmt
