{-|
Module      : HOI4.Handlers.Politics
Description : A country's politics

Handlers for ideologies and parties, autonomy, the ruling party and its
leader, game rules, popularities, resistance and the balance of power.
-}
module HOI4.Handlers.Politics (
        ideologyPopularity
    ,   beliefIcon
    ,   partyIconOf
    ,   ideologyIconLoc
    ,   partyIconLoc
    ,   withPartyIcon
    ,   setAutonomy
    ,   setPolitics
    ,   hasCountryLeader
    ,   setPartyName
    ,   startCivilWar
    ,   setRule
    ,   setPopularities
    ,   powerBalanceRange
    ,   compareAutonomyState
    ,   tabledContestedOwner
    ,   addResistanceTarget
    ,   addPowerBalanceModifier
    ,   powerBalanceModifier
    ,   addPowerBalanceValue
    ,   powerBalanceId
    ) where

import Data.Char (toUpper)
import Data.Foldable (fold)
import qualified Data.HashMap.Strict as HM
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Control.Monad (foldM)

import Debug.Trace

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (formatMonths, iquotes, typewriterText, colourPc, reducedNum)
import ParseWarnings (ParseWarning (..), warn)
import QQ -- everything
import SettingsTypes (LocArg (..))
import StatementUtils -- everything

import HOI4.GameTextTable (Slot (..))
import HOI4.Handlers.GameText (Comparison (..), Facts (..), facts, ownOr, ownOrScript)
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Templates
import HOI4.Types -- everything
import HOI4.WikiTables (iconTerm)

import HOI4.Handlers.Core (msgToPP, preMessage, preStatement, underLast)
import HOI4.Handlers.Generic (numericCompare, parseTA, parseTV, TextAtom (..), tabledFlag, tabledState, TextValue (..))
import HOI4.Handlers.Modifiers (modifierMSG)

-- | The game keeps two words for every ideology: the one its party and the
-- people in it go by -- Fascist, Communist -- and the one the belief itself
-- goes by -- Fascism, Communism. Script writes neither, only the word it files
-- the ideology under, so which of the two a line wants has to be said here.
--
-- This is the word for the belief, which is the wiki's own key for the icon
-- rather than anything the game says: a capital on what script wrote, except
-- where the wiki knows the ideology by another name altogether.
beliefTerm :: Text -> Text
beliefTerm atom
    | termed /= atom = termed
    | otherwise = case T.uncons atom of
        Just (c, rest) -> T.cons (toUpper c) rest
        Nothing -> atom
    where termed = iconTerm atom

-- | The wiki's icon for an ideology, named as the belief: what a change in
-- popularity is about is the ideology, not the people who hold it.
beliefIcon :: Text -> Text
beliefIcon = iconText . beliefTerm

-- | The wiki's icon for an ideology, named as the party: the word that belongs
-- in "the ... party", which is the one the game itself localizes the ideology
-- to. An atom that names no ideology at all can stand where one does -- a
-- pronoun for whichever party rules, a country whose government is being
-- matched -- and is left to the icon template as it is written.
partyIconOf :: Monad m => Text -> PPT m Text
partyIconOf atom = do
    subideos <- getIdeology
    if atom `elem` HM.elems subideos
        then iconText <$> getGameL10n atom
        else return (iconText atom)

-- | Icon and localization for an ideology whose popularity is changing. The
-- wiki writes the ideology as its icon with the name after it. A scope pronoun
-- in the ideology's place means whichever party rules the country in question,
-- which has no one icon to show, so none is given and the message says so in
-- words.
ideologyIconLoc :: Monad m => Text -> PPT m (Text,Text)
ideologyIconLoc atom = do
    (_, what) <- tryLocAndIcon atom
    return (if isPronoun atom then mempty else beliefIcon atom, what)

-- | As 'ideologyIconLoc', for a line about the party rather than the belief.
partyIconLoc :: Monad m => Text -> PPT m (Text,Text)
partyIconLoc atom = do
    (_, what) <- tryLocAndIcon atom
    ico <- partyIconOf atom
    return (if isPronoun atom then mempty else ico, what)

-- | Handler for a statement whose RHS names the ideology of a party.
withPartyIcon :: Monad m =>
    (Text -> Text -> ScriptMessage) -> StatementHandler m
-- A variable holding the ideology names no one party, so there is no icon to
-- show for it and the message says so in words.
withPartyIcon msg stmt@[pdx| %_ = $vartag:$var |] = do
    mtagloc <- tagged vartag var
    maybe (preStatement stmt) (ownOr stmt (facts []) . msg "") mtagloc
-- The party's icon fills in the game's wording for the statement. A pronoun
-- stands for whichever party a country has, which no icon shows, so there the
-- handler's own message says it in words. So does a country's tag, which asks
-- for the party that rules that country: the country is named by its flag
-- rather than taken for a party.
withPartyIcon msg stmt@[pdx| %_ = ?key |]
    | isTag key = ownOr stmt (facts []) . msg "" =<< flagText (Just HOI4Country) key
    | otherwise = do
        what <- Doc.doc2text <$> allowPronoun Nothing (fmap Doc.strictText . getGameL10n) key
        ico <- partyIconOf key
        ownOr stmt (facts [ (SlotParty, LocWiki ico) | not (T.null ico), not (isPronoun key) ])
                   (msg ico what)
withPartyIcon _ stmt = preStatement stmt

------------------------------
-- Handler for set_autonomy --
------------------------------
data SetAutonomy = SetAutonomy
        {   sa_target :: Maybe Text
        ,   sa_autonomy_state :: Maybe Text
        ,   sa_freedom_level :: Maybe Double
        ,   sa_end_wars :: Bool
        ,   sa_end_civil_wars :: Bool
        }

newSA :: SetAutonomy
newSA = SetAutonomy Nothing Nothing Nothing True True

setAutonomy :: forall m. Monad m =>
    (Text -> Text -> Text -> Double -> Text -> ScriptMessage) -> StatementHandler m
setAutonomy msg stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_sa =<< foldM addLine newSA scr
    where
        addLine :: SetAutonomy -> GenericStatement -> PPT m SetAutonomy
        addLine sa [pdx| target = $vartag:$var |] = do
            flagd <- eflag (Just HOI4Country) (Right (vartag,var))
            return sa { sa_target = flagd }
        addLine sa [pdx| target = ?txt |] = do
            flagd <- eflag (Just HOI4Country) (Left txt)
            return sa { sa_target = flagd }
        addLine sa [pdx| autonomy_state = $txt |] =
            return sa { sa_autonomy_state = Just txt }
        addLine sa [pdx| autonomous_state = $txt |] =
            return sa { sa_autonomy_state = Just txt }
        addLine sa [pdx| freedom_level = !amt |] =
            return sa { sa_freedom_level = Just (amt :: Double) }
        addLine sa [pdx| end_wars = $yn |] =
            return sa { sa_end_wars = False }
        addLine sa [pdx| end_civil_wars = $yn |] =
            return sa { sa_end_civil_wars = False }
        addLine sa [pdx| release_non_owned_controlled = %_|] =
            return sa
        -- Book-keeping for which states change controller along with the
        -- autonomy change; nothing the reader would see.
        addLine sa [pdx| force_change_controller_for_non_ally_controlled = %_|] =
            return sa
        addLine sa stmt
            = warn (UnknownSection "set_autonomy" stmt) $ return sa
        pp_sa sa = do
            let endwar = case (sa_end_wars sa, sa_end_civil_wars sa) of
                    (True, True) -> T.pack " and end wars and civil wars for subject"
                    (True, False) -> T.pack " and end wars for subject"
                    (False, True) -> T.pack " and end civil wars for subject"
                    _ -> ""
                freedom = fromMaybe 0 (sa_freedom_level sa)
                autonomy_state = fromMaybe "<!-- Check Script -->" (sa_autonomy_state sa)
                target = fromMaybe "<!-- Check Script -->" (sa_target sa)
            autonomy <- getGameL10n autonomy_state
            return $ msg target (iconText autonomy) autonomy freedom endwar
setAutonomy _ stmt = preStatement stmt

------------------------------
-- Handler for set_politics --
------------------------------
data SetPolitics = SetPolitics
        {   sp_ruling_party :: Text
        ,   sp_ruling_partyvar :: Maybe Text
        ,   sp_elections_allowed :: Maybe Text
        ,   sp_election_frequency :: Maybe Double
        ,   sp_election_frequencyvar :: Maybe Text
        }

newSP :: SetPolitics
newSP = SetPolitics "<!-- Check Script -->" Nothing Nothing Nothing Nothing

-- | Handler for @set_politics@, which the game-text table words as a heading
-- with a line under it for each thing the script sets.
setPolitics :: forall m. Monad m => StatementHandler m
setPolitics stmt@[pdx| %_ = @scr |]
    = pp_sp =<< foldM addLine newSP scr
    where
        addLine :: SetPolitics -> GenericStatement -> PPT m SetPolitics
        addLine sp [pdx| ruling_party = $txt |] = return sp { sp_ruling_party = txt }
        -- The party is picked at run time from a variable holding an ideology
        -- group; there is no name to localize, only the variable to show.
        addLine sp [pdx| ruling_party = $vartag:$var |] =
            return sp { sp_ruling_partyvar = Just (vartag <> ":" <> var) }
        addLine sp [pdx| elections_allowed = ?yn |] = return sp { sp_elections_allowed = Just (T.toLower yn) }
        addLine sp [pdx| last_election = %_ |] = return sp
        addLine sp [pdx| election_frequency = $txt |] =
            return sp { sp_election_frequencyvar = Just txt }
        addLine sp [pdx| election_frequency = !amt |] =
            return sp { sp_election_frequency = Just (amt :: Double) }
        addLine sp [pdx| long_name = $yn |] = return sp
        addLine sp [pdx| name = $yn |] = return sp
        addLine sp stmt
            = warn (UnknownSection "set_politics" stmt) $ return sp
        pp_sp sp = do
            let freq = fromMaybe 0 (sp_election_frequency sp)
            (partyicon, party) <- case sp_ruling_partyvar sp of
                Just pv -> return ("", typewriterText pv)
                Nothing -> do
                    party <- getGameL10n (sp_ruling_party sp)
                    return (iconText party, party)
            let msg = case sp_election_frequencyvar sp of
                    Just freqvar -> MsgSetPoliticsVar partyicon party freqvar
                    _ -> MsgSetPolitics partyicon party freq
                values = [ (SlotField "ruling_party", LocWiki (if T.null partyicon then party else partyicon)) ]
                    ++ [ (SlotField "elections_allowed", LocText yn) | Just yn <- [sp_elections_allowed sp] ]
                    ++ [ (SlotField "election_frequency", LocText (formatMonths n)) | Just n <- [sp_election_frequency sp], n > 0 ]
                    ++ [ (SlotField "election_frequency", LocWiki (typewriterText v)) | Just v <- [sp_election_frequencyvar sp] ]
            ownOr stmt (facts values) msg
setPolitics stmt = preStatement stmt

------------------------------------
-- Handler for has_country_leader --
------------------------------------
foldCompound "hasCountryLeader" "HasLeader" "hcl"
    []
    [CompField "character" [t|Text|] Nothing False
    ,CompField "ruling_only" [t|Text|] Nothing False
    ,CompField "name" [t|Text|] Nothing False
    ,CompField "id" [t|Double|] Nothing False
    ]
    [|  do
        let charjust = case (_character, _name, _id) of
                (Just character, _, _) -> character
                (_, Just name, _) -> name
                (_, _, Just id)-> T.pack $ show (floor id :: Integer)
                _ -> "<!-- Check Script -->"
        charloc <- getGameL10n charjust
        return $ MsgHasCountryLeader charloc
    |]

------------------------------------
-- Handler for has_country_leader --
------------------------------------
foldCompound "setPartyName" "SetPartyName" "spn"
    []
    [CompField "ideology" [t|Text|] Nothing True
    ,CompField "long_name" [t|Text|] Nothing False
    ,CompField "name" [t|Text|] Nothing True
    ]
    [|  do
        let long_name = fromMaybe "" _long_name
        long_loc <- getGameL10n long_name
        short_loc <- getGameL10n _name
        ideoicon <- partyIconOf _ideology
        return $ MsgSetPartyName ideoicon short_loc long_loc
    |]

startCivilWar :: forall m. Monad m => StatementHandler m
startCivilWar stmt@[pdx| %_ = @scr |] = do
    let (_ideology, _) = extractStmt (matchLhsText "ideology") scr
        (_size, _) = extractStmt (matchLhsText "size") scr
    size <- case _size of
        Just [pdx| %_ = !num |] -> return $ templateColor'(reducedNum (colourPc False) num)
        Just [pdx| %_ = ?var |] -> return var
        _ -> return "<!-- Check Script -->"
    ideology <- case _ideology of
        Just [pdx| %_ = $txt |] -> getGameL10n txt
        _ -> return "<!-- Check Script -->"
    msgToPP $ MsgStartCivilWar ideology size
startCivilWar stmt = preStatement stmt

-- | Handler for set_rule
setRule :: forall m. Monad m =>
    (Double -> ScriptMessage) -- ^ Message to use as the block header
    -> StatementHandler m
setRule header stmt@[pdx| %_ = @scr |]
    = do
        -- @desc@ names a piece of text the game shows in place of the wording a
        -- rule would otherwise be given. It is not a rule and is not one of the
        -- ones counted.
        let (_, rules) = extractStmt (matchLhsText "desc") scr
        rules_pp'd <- ppRules rules
        let numrules = fromIntegral $ length rules
        heading <- ownOr stmt (facts []) (header numrules)
        return (underLast heading rules_pp'd)
    where
        ppRules :: GenericScript -> PPT m Lines
        ppRules scr = concat <$> mapM ppRule scr
        ppRule :: StatementHandler m
        ppRule stmt@[pdx| $lhs = ?yn |] =
            case yn of
                "yes" -> do
                    let lhst = T.toUpper lhs
                    loc <- getGameL10n lhst
                    msgToPP $ MsgSetRuleYesNo "{{icon|yes}}" loc
                "no" -> do
                    let lhst = T.toUpper lhs
                    loc <- getGameL10n lhst
                    msgToPP $ MsgSetRuleYesNo "{{icon|no}}" loc
                _ -> preStatement stmt
        ppRule stmt = warn (UnknownSection "set_rule" stmt) (preStatement stmt)
setRule _ stmt = preStatement stmt

setPopularities :: Monad m => StatementHandler m
setPopularities stmt@[pdx| %_ = @scr |] = do
    popmsg <- fold <$> traverse getpops scr
    heading <- ownOr stmt (facts []) MsgSetPopularities
    return (underLast heading popmsg)
    where
        getpops [pdx| $ideo = !num |] = do
            ideoloc <- getGameL10n ideo
            msgToPP $ MsgSetPopularity (beliefIcon ideo) ideoloc num
        getpops [pdx| $ideo = ?txt |] = do
            ideoloc <- getGameL10n ideo
            msgToPP $ MsgSetPopularityVar (beliefIcon ideo) ideoloc txt
        getpops other = preStatement other
setPopularities stmt = preStatement stmt

--------------------------------------------
-- handler for force_enable_resistance    --
--------------------------------------------

-------------------------------------------
-- handler for is_power_balance_in_range --
-------------------------------------------

data PowerBalanceRange = PowerBalanceRange
        {   pbr_id :: Text
        ,   pbr_range :: Text
        ,   pbr_comp :: Double
        }

newPBR :: PowerBalanceRange
newPBR = PowerBalanceRange "<!--Check Script-->" "<!--Check Script-->" 0

powerBalanceRange :: forall m. Monad m => StatementHandler m
powerBalanceRange stmt@[pdx| %_ = @scr |] = do
    pbr <- foldM addLine newPBR scr
    idloc <- getGameL10n (pbr_id pbr)
    rangeloc <- getGameL10n (pbr_range pbr)
    let side
            | pbr_comp pbr > 0 = "right"
            | pbr_comp pbr < 0 = "left"
            | otherwise = "at"
    ownOrScript stmt (facts
        [ (SlotField "id", LocWiki (idloc <> "<!--" <> pbr_id pbr <> "-->"))
        , (SlotName, LocText rangeloc)
        , (SlotField "range", LocWiki ("<!--" <> pbr_range pbr <> "-->"))
        , (SlotOption, LocText side) ]) Nothing
    where
        addLine :: PowerBalanceRange -> GenericStatement -> PPT m PowerBalanceRange
        addLine pbr [pdx| id = ?txt |] = return pbr { pbr_id = txt }
        addLine pbr [pdx| range = ?txt |] = return pbr { pbr_range = txt }
        addLine pbr [pdx| range > ?txt |] = return pbr { pbr_range = txt, pbr_comp = 1 }--right
        addLine pbr [pdx| range < ?txt |] = return pbr { pbr_range = txt, pbr_comp = -1 }--left
        addLine pbr stmt = warn (UnknownSection "powerBalanceRange" stmt) $ return pbr
powerBalanceRange stmt = preStatement stmt

---------------------------------------
-- Handler for compare_autonomy_state --
---------------------------------------
-- | Handler for @compare_autonomy_state@, which ranks the subject's autonomy
-- level against a named one. It is written with a @>@ or a @<@ to compare, and
-- with an @=@ it asks for that level itself.
compareAutonomyState :: Monad m => StatementHandler m
compareAutonomyState stmt = case stmt of
    [pdx| %_ > $lvl |] -> withLevel More lvl
    [pdx| %_ < $lvl |] -> withLevel Less lvl
    [pdx| %_ = $lvl |] -> withLevel Exactly lvl
    _ -> preStatement stmt
    where
        withLevel comparison lvl = do
            loc <- getGameL10n lvl
            ownOrScript stmt (facts [(SlotName, LocText loc)]) { fcCompare = Just comparison } Nothing

-------------------------------------
-- Handler for the contested owners --
-------------------------------------
-- | Handler for @add_contested_owner@ and the statements that go with it, which
-- put a second claimant on a state, take one off or ask after one, in the words
-- of the game-text table. Each is written from either side, so the one name it
-- takes is a country in a state scope and a state in a country scope.
tabledContestedOwner :: Monad m => StatementHandler m
tabledContestedOwner stmt@[pdx| %_ = !(_ :: Double) |] = tabledState stmt
tabledContestedOwner stmt = tabledFlag stmt

-------------------------------------
-- Handler for add_resistance_target --
-------------------------------------
-- | Handler for @add_resistance_target@, which moves the resistance a state
-- settles at. The tooltip names the reason the game gives the player for it.
addResistanceTarget :: forall m. Monad m => StatementHandler m
addResistanceTarget stmt@[pdx| %_ = @scr |] =
    case foldl' addLine (Nothing, Nothing, Nothing) scr of
        (Just amount, mtip, mdays) -> do
            tiploc <- traverse getGameL10n mtip
            msgToPP (MsgAddResistanceTarget amount (fromMaybe 0 mdays) (fromMaybe "" tiploc))
        _ -> preStatement stmt
    where
        addLine (a, t, d) [pdx| amount = !n |] = (Just n, t, d)
        addLine (a, t, d) [pdx| tooltip = $tip |] = (a, Just tip, d)
        addLine (a, t, d) [pdx| days = !n |] = (a, t, Just n)
        -- Whose occupation the target applies to. The state is in scope either
        -- way, so this narrows which occupier rather than saying anything new.
        addLine acc [pdx| occupier = %_ |] = acc
        addLine acc [pdx| occupied = %_ |] = acc
        addLine acc stmt = warn (UnknownSection "add_resistance_target" stmt) acc
addResistanceTarget stmt@[pdx| %_ = !amount |] = msgToPP (MsgAddResistanceTarget amount 0 "")
addResistanceTarget stmt = preStatement stmt

-- | Handler for a statement naming a balance of power and one of its
-- modifiers, which the game-text table words. Each is named with its key behind
-- it for whoever edits the page.
powerBalanceModifier :: forall m. Monad m => StatementHandler m
powerBalanceModifier stmt@[pdx| %_ = @scr |] = case parseTA "id" "modifier" scr of
    TextAtom (Just idpob) (Just modi) -> do
        idloc <- fromMaybe (typewriterText idpob) <$> tryLoc idpob
        modloc <- getGameL10n modi
        ownOrScript stmt (facts
            [ (SlotField "id", LocWiki (idloc <> "<!--" <> idpob <> "-->"))
            , (SlotName, LocText modloc)
            , (SlotField "modifier", LocWiki ("<!--" <> modi <> "-->")) ]) Nothing
    _ -> preStatement stmt
powerBalanceModifier stmt = preStatement stmt

--------------------------------------------
-- Handler for add_power_balance_modifier --
--------------------------------------------

addPowerBalanceModifier :: forall m. Monad m => StatementHandler m
addPowerBalanceModifier stmt@[pdx| %_ = @scr |] =
    pp_ta (parseTA "id" "modifier" scr)
    where
        pp_ta :: TextAtom -> PPT m Lines
        pp_ta ta = case (ta_what ta, ta_atom ta) of
            (Just idpob, Just modi) -> do
                mmod <- HM.lookup modi <$> getModifiers
                midpob_loc <- getGameL10nIfPresent idpob
                let idpob_loc = fromMaybe (typewriterText idpob) midpob_loc
                case mmod of
                    Just mod -> do
                        effect <- fold <$> traverse (modifierMSG False "") (modEffects mod)
                        let name = modLocName mod
                            locName = maybe (typewriterText modi) (Doc.doc2text . iquotes) name
                        return [Line (MsgAddPowerBalanceModifier idpob_loc idpob locName modi) effect]
                    _ -> trace ("add_power_balance_modifier: Modifier " ++ T.unpack modi ++ " not found") $ preStatement stmt
            _-> preStatement stmt
addPowerBalanceModifier stmt = warn (UnknownSection "add_power_balance_modifier" stmt) $ preStatement stmt

-----------------------------------------
-- Handler for add_power_balance_value --
-----------------------------------------

-- | Handler for @add_power_balance_value@, which moves a balance of power. The
-- sign of the value says which way it moves; @tooltip_side@ names the side the
-- game credits the move to in its tooltip, so it is named in the message too
-- where script gives it.
addPowerBalanceValue :: forall m. Monad m => StatementHandler m
addPowerBalanceValue stmt@[pdx| %_ = @scr |] = do
    let (mside, rest) = extractStmt (matchLhsText "tooltip_side") scr
        tv = parseTV "id" "value" rest
    msideloc <- case mside of
        Just [pdx| %_ = $side |] -> Just <$> getGameL10n side
        _ -> return Nothing
    case (tv_what tv, tv_value tv, tv_var tv) of
        (Just what, Just value, _) -> do
            wloc <- getGameL10n what
            -- The game words the move by the side it goes towards, with an
            -- arrow for which way that is, and the share without its sign.
            let values = [ (SlotField "id", LocText wloc), (SlotField "trend", LocWiki (bopArrow value))
                         , (SlotField "value", LocNum (abs value)) ]
                    ++ [ (SlotField "tooltip_side", LocText side) | Just side <- [msideloc] ]
            ownOr stmt (facts values) $ case msideloc of
                Just side -> MsgAddPowerBalanceValueSide wloc what side value
                Nothing -> MsgAddPowerBalanceValue wloc what value
        (Just what, _, Just var) -> do
            wloc <- getGameL10n what
            msgToPP $ MsgAddPowerBalanceValueVar wloc what var
        _ -> preStatement stmt
addPowerBalanceValue stmt = preStatement stmt

-- | The arrow the wiki draws a balance of power's move with, by which way it
-- goes: right for a gain, left for a loss.
bopArrow :: Double -> Text
bopArrow value
    | value < 0 = "{{icon|bop left}} "
    | value > 0 = "{{icon|bop right}} "
    | otherwise = ""

-- | Handler for @has_power_balance@ and @remove_power_balance@, which name a
-- balance of power in a block, filling the slot @id@ of the game-text table's
-- words with its name.
powerBalanceId :: Monad m => (Text -> ScriptMessage) -> StatementHandler m
powerBalanceId msg stmt@[pdx| %_ = @scr |] = case scr of
    [[pdx| id = ?key |]] -> do
        loc <- getGameL10n key
        ownOr stmt (facts [(SlotField "id", LocText loc)]) (msg loc)
    _ -> preStatement stmt
powerBalanceId _ stmt = preStatement stmt

-- | Handler for an ideology's own name used as a trigger, which compares how
-- popular the ideology is. The wiki's icon template knows each ideology by its
-- name with a capital, and the non-aligned by the name the game shows for them.
ideologyPopularity :: Monad m => Text -> StatementHandler m
ideologyPopularity ideology = numericCompare "more than" "less than"
    (MsgIdeologyPopularity shown) (MsgIdeologyPopularityVar shown)
    where
        shown = "{{icon|" <> capital (iconTerm ideology) <> "|1}}"
        capital t = T.toUpper (T.take 1 t) <> T.drop 1 t
