{-|
Module      : HOI4.Handlers.Tooltips
Description : Tooltips

Handlers for the tooltips script writes to say in a sentence what its
machinery comes to, and the readers of the localization keys and formatters
those tooltips are written with.
-}
module HOI4.Handlers.Tooltips (
        effectTooltip
    ,   eventOptionTooltip
    ,   tooltipWith
    ,   customTriggerTooltip
    ,   customOverrideTooltip
    ,   locKeyText
    ) where

import Data.Char (isDigit, isUpper)
import Data.Foldable (fold)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.List (find, minimumBy)
import Data.Ord (comparing)
import Data.Maybe
import Data.Text (Text)
import Data.Traversable (for)
import qualified Data.Text as T

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (splitTemplate, typewriterText)
import System.FilePath (takeBaseName)
import QQ -- everything
import SettingsTypes (concatMapM, LocArg (..))
import StatementUtils -- everything

import {-# SOURCE #-} HOI4.Common (ppMany)
import HOI4.GameL10n (getGameL10nRaw, locPlaceholders)
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.Core (compoundMessage, msgToPP, negationFallback, plainLine, preStatement, tooltipText, underLast)
import HOI4.Handlers.Events (decisionName)
import HOI4.Handlers.Modifiers (handleModifier, modifierMSG)

-- | Handler for @effect_tooltip@, which shows the effects inside it without
-- executing them.
effectTooltip :: Monad m => StatementHandler m
effectTooltip [pdx| %_ = @scr |]
    -- The tooltip says what the effects inside it would do without doing them,
    -- so what it holds is written where the tooltip itself stood. A line of its
    -- own would say nothing, and would put its contents a step further in than
    -- the effects standing beside it.
    = ppMany scr
effectTooltip stmt = preStatement stmt

--------------
-- tooltips --
--------------

-- | Handler for @custom_effect_tooltip@. A tooltip is usually a localization key
-- on its own, but it can also be a block naming the key together with values for
-- the arguments its text is written with.
--
-- Tooltips are worth the trouble of reading: script hides the machinery of an
-- effect in a @hidden_effect@ and puts a tooltip next to it saying in one
-- sentence what the machinery comes to, so the text a tooltip names is the
-- game's own summary of an effect we would otherwise have to spell out.
-- | Handler for @event_option_tooltip@, which stands next to the effect that
-- will offer an event and says what picking one of its options comes to. What
-- the game draws is that option's effects, not the words written on its button,
-- so the effects are what we write out.
--
-- The option is named by its localization key, which by convention is the id of
-- the event it belongs to with the option's letter on the end, so the event to
-- look in is everything up to the last dot.
eventOptionTooltip :: Monad m => StatementHandler m
eventOptionTooltip stmt@[pdx| %_ = ?key |] = do
    events <- getEvents
    let eid = T.dropEnd 1 (T.dropWhileEnd (/= '.') key)
    case HM.lookup eid events of
        Just evt | Just opt <- find isNamedKey (fromMaybe [] (hoi4evt_options evt)) -> do
            -- The effects belong to that event, so the pronouns mean what
            -- they do inside it. Its FROM is whoever fires it: script writes
            -- this tooltip beside its own firing of the event, so the ROOT
            -- of the script in hand is who that is, and failing that, an
            -- event everything fires from one country is that country's.
            -- Its ROOT -- the recipient -- is not known here.
            mfirer <- getRootIdent >>= \case
                Just val -> return (Just val)
                Nothing -> fmap ScopeValGuess <$> eventFirerTag eid
            -- Where script writes a line before this tooltip, the effects are
            -- listed under that line ('HOI4.Handlers.Chunks.chunkOptionTooltips').
            withRootIdent Nothing $ withFromIdent mfirer $ withThisIdent Nothing $
                setIsInEffect True (ppMany (fromMaybe [] (hoi4opt_effects opt)))
        _ -> preStatement stmt
    where isNamedKey opt = hoi4opt_name opt == Just key
eventOptionTooltip stmt = preStatement stmt

tooltipWith :: Monad m =>
    (Text -> ScriptMessage) -> StatementHandler m
tooltipWith msg stmt@[pdx| %_ = @scr |] =
    case extractStmt (matchLhsText "localization_key") scr of
        (Just [pdx| %_ = ?key |], rest) -> do
            args <- HM.fromList . catMaybes <$> traverse locArg rest
            tooltipText msg =<< linkNamed key =<< locKeyText args key
        _ -> preStatement stmt
tooltipWith msg [pdx| %_ = ?key |] = tooltipText msg =<< linkNamed key =<< locKeyText HM.empty key
tooltipWith _ stmt = preStatement stmt

-- | Link the decisions, decision categories and events a tooltip names. Most
-- tooltips that tell the player of a decision or an event write its name out,
-- where script would have given its id, so the name is all there is to find it
-- by. A name is taken for one only where the tooltip picks it out in colour,
-- as the game's own lines do with the names they are given, and speaks of
-- decisions, missions or events; and only where one page lists what goes by
-- that name. Of several files that do, the one the tooltip stands in is meant,
-- or failing that the one of the country its key is written for. A name on
-- another country's page is not taken for it at all: countries share names
-- for things that have nothing to do with one another. An event has to be
-- called one just before its name, since a title is as often a focus's too.
linkNamed :: Monad m => Text -> Text -> PPT m Text
linkNamed key txt
    | not (decisionsMeant || eventsMeant) || not (opening `T.isInfixOf` txt) = return txt
    | otherwise = do
        names <- getNamedLinks
        here <- maybe "" (T.toLower . T.pack . takeBaseName) <$> getCurrentFile
        countries <- getCountryHistory
        let ours l = lowerFile l == here || case T.breakOn "_" (T.pack (nl_file l)) of
                (fileTag, _) | fileTag `HM.member` countries -> T.toLower fileTag == tag
                _ -> True
        return (go (\name -> filter ours <$> HM.lookup name names) here "" txt)
    where
        opening = "{{color|"
        lowered = T.toLower txt
        decisionsMeant = any (`T.isInfixOf` lowered) ["decision", "mission"]
        eventsMeant = "event" `T.isInfixOf` lowered
        go names here before rest = case T.breakOn opening rest of
            (plain, coloured) | T.null coloured -> plain
                              | otherwise -> case splitTemplate (T.drop (T.length opening) coloured) of
                Nothing -> rest
                Just (code, body, after) ->
                    let before' = before <> plain
                        shown = maybe body (\l -> wikiLink (template l) (nl_file l) (nl_anchor l) body)
                            (pick here before' after =<< names body)
                    in plain <> opening <> code <> "|" <> shown <> "}}"
                        <> go names here (before' <> body) after
        template l = case nl_kind l of
            NamedEvent -> "EventLink"
            _ -> "DecisionLink"
        -- Which kind of thing the words around a name say it is, where they say.
        pick here before after found = listToMaybe (mapMaybe (\kind -> oneOf here (filter ((== kind) . nl_kind) found)) kinds)
            where
                next = T.toLower (T.stripStart after)
                prior = T.dropWhileEnd (`elem` (" '\"" :: String)) (T.toLower before)
                categoryNamed = any (`T.isPrefixOf` next) ["decisions", "on-map decisions", "category", "categories", "decision category"]
                eventNamed = "event" `T.isSuffixOf` prior
                decisionKinds = [ kind | decisionsMeant
                                , kind <- if categoryNamed then [NamedCategory, NamedDecision] else [NamedDecision, NamedCategory] ]
                kinds = if eventNamed then NamedEvent : decisionKinds else decisionKinds
        oneOf here found = listToMaybe
            [ minimumBy (comparing nl_anchor) group
            | group <- [filter ((== here) . lowerFile) found, filter tagged found, found]
            , l : ls <- [group]
            , all ((== nl_file l) . nl_file) ls ]
        lowerFile = T.toLower . T.pack . nl_file
        tag = case T.breakOn "_" key of
            (t, rest) | T.length t == 3, T.all isUpper t, not (T.null rest) -> T.toLower t
            _ -> ""
        tagged l = not (T.null tag)
            && (tag `T.isPrefixOf` lowerFile l || (tag <> "_") `T.isPrefixOf` T.toLower (nl_anchor l))

-- | Handler for @custom_trigger_tooltip@, which shows its own sentence in
-- place of the triggers inside it. That sentence is all the game ever shows
-- of the block, so it stands alone where the block stood, with the hidden
-- triggers dropped: a lone line can read on from whatever the block was
-- written under, where a heading and a list cannot. A block with no sentence
-- to show falls back to listing its triggers under a heading, which is more
-- than the game says, but the wiki has nothing else to say there.
customTriggerTooltip :: Monad m => StatementHandler m
customTriggerTooltip stmt@[pdx| %_ = @scr |] = do
    negated <- getNegated
    if negated then deniedTooltip else do
        shown <- concatMapM (tooltipWith MsgUnprocessed) tooltips
        if null shown
            then compoundMessage MsgCustomTriggerTooltip stmt
            else return shown
    where
        tooltips = [tt | tt@[pdx| tooltip = %_ |] <- scr]
        -- Under a NOT the game shows the sentence written for that with
        -- @not_tooltip@, or failing one, the tooltip's own key with @_NOT@ on the
        -- end, where the localization has that key. Where there is neither, the
        -- block is written as holding and denied. The sentences written for a NOT
        -- already say the block does not hold, so they are written as they
        -- stand, even where the script for one could not be made out.
        deniedTooltip = do
            written <- withNegated False $
                concatMapM (tooltipWith MsgUnprocessed) [tt | tt@[pdx| not_tooltip = %_ |] <- scr]
            implied <- if null written then withNegated False (concatMapM notKeyed tooltips) else return []
            case written ++ implied of
                [] -> negationFallback =<< withNegated False (customTriggerTooltip stmt)
                shown -> return shown
        notKeyed tt = case notVersion tt of
            Just (key, tt') -> do
                exists <- isJust <$> getGameL10nIfPresent key
                if exists then tooltipWith MsgUnprocessed tt' else return []
            Nothing -> return []
        notVersion [pdx| %lhs = ?key |] =
            Just (key <> "_NOT", Statement lhs OpEq (GenericRhs (key <> "_NOT") []))
        notVersion [pdx| %lhs = @inner |] =
            case extractStmt (matchLhsText "localization_key") inner of
                (Just [pdx| %klhs = ?key |], rest) -> Just
                    ( key <> "_NOT"
                    , Statement lhs OpEq (CompoundRhs
                        (Statement klhs OpEq (GenericRhs (key <> "_NOT") []) : rest)))
                _ -> Nothing
        notVersion _ = Nothing
customTriggerTooltip stmt = preStatement stmt

-- | Handler for @custom_override_tooltip@, which runs the effects inside it but
-- shows only its own sentence in place of theirs. What the game hides here is
-- exactly what the wiki is for, so the sentence heads the block and the effects
-- are written out under it.
customOverrideTooltip :: Monad m => StatementHandler m
customOverrideTooltip stmt@[pdx| %_ = @scr |] = do
    let (mtooltip, rest) = extractStmt (matchLhsText "tooltip") scr
    ttmsg <- maybe (return []) (tooltipWith MsgTooltip) mtooltip
    script_pp'd <- ppMany rest
    -- With no sentence to stand under, the effects stand where it would have.
    return $ underLast ttmsg script_pp'd
customOverrideTooltip stmt = preStatement stmt

-- | The text a tooltip's localization key comes to. A key is usually just a key,
-- but it can instead ask one of the game's formatters for something the game
-- works out as it draws the tooltip, written as the formatter's name, a @|@, and
-- the token to apply it to.
locKeyText :: Monad m => HashMap Text LocArg -> Text -> PPT m Text
locKeyText args key = case T.stripPrefix "|" rest of
    Just token -> fromMaybe (typewriterText key) <$> locFormatter fmt token
    Nothing -> do
        decisions <- decisionsNamed
        fillConstants =<< getGameL10nArgs (HM.union args decisions) key
    where
        (fmt, rest) = T.breakOn "|" key
        -- A tooltip that says which decision it is about by that decision's
        -- key, in a placeholder, gets the decision as a link, as a statement
        -- naming it would. Most tooltips write the name out instead, and
        -- nothing in those says which decision is meant.
        decisionsNamed = do
            mraw <- getGameL10nRaw key
            decs <- getDecisions
            fmap HM.fromList . for [ k | k <- maybe [] locPlaceholders mraw, k `HM.member` decs ] $ \k ->
                (,) k . LocWiki <$> (decisionLink k =<< decisionName k)

-- | What one of the game's localization formatters comes to when applied to a
-- token, or 'Nothing' for one we cannot work out, which is left as written for a
-- human to fill in. The eight the game documents are of two kinds: those that
-- name or describe one thing, which come to a phrase, and those that say what
-- something grants, which come to a line apiece.
--
-- Several are documented as needing the country the tooltip is drawn for, but
-- only @country_culture@ reads it for anything: to prefer a country's own wording
-- over the generic one. A wiki page has no country, so the generic wording is
-- what we use, which is the wording the game itself uses for every country that
-- has nothing of its own to say.
locFormatter :: Monad m => Text -> Text -> PPT m (Maybe Text)
locFormatter fmt token = case fmt of
    "character_name" -> Just <$> getCharacterName token
    "idea_name" -> do
        ides <- getIdeas
        traverse (getGameL10n . id_name) (HM.lookup token ides)
    "idea_desc" -> do
        ides <- getIdeas
        return (id_desc_loc =<< HM.lookup token ides)
    -- An advisor is an idea, and the post's own entry names the character rather
    -- than describing them, so the description wanted is the idea's.
    "advisor_desc" -> do
        charto <- getCharToken
        descOf $ case HM.lookup token charto of
            Just adv -> adv_idea_token adv
            Nothing -> token
    "country_leader_desc" -> descOf token
    "country_culture" -> getGameL10nIfPresent token
    "building_state_modifier" -> do
        blds <- getBuildings
        case bld_state_modifiers =<< HM.lookup token blds of
            Just mods -> Just <$> (messageLines =<< handleModifier mods)
            Nothing -> return Nothing
    "tech_effect" -> do
        techs <- concat . HM.elems <$> getTechnologies
        case find ((token ==) . tech_id) techs of
            Just tech -> Just <$> (messageLines =<< techEffect tech)
            Nothing -> return Nothing
    _ -> return Nothing
    where descOf key = getGameL10nIfPresent (key <> "_desc")

-- | Write out messages as the lines of a tooltip's text. A tooltip goes into a
-- single list item, so what would otherwise have been the list's own nesting has
-- to be spelled out. The game asks for a particular indent with an @INDENT@
-- argument, which wiki markup has no use for.
messageLines :: Monad m => Lines -> PPT m Text
messageLines said = T.intercalate "\n" <$> traverse line msgs
    where
        msgs = levelled 0 said
        base = if null msgs then 0 else minimum (map fst msgs)
        line (i, msg) = (T.replicate (2 * max 0 (i - base)) "&nbsp;" <>) . T.strip
                            <$> messageText msg

-- | What finishing a technology comes to: whatever it makes available, the
-- modifiers it gives the country, and the stats it improves for the units it
-- applies to.
techEffect :: Monad m => HOI4Technology -> PPT m Lines
techEffect tech = do
    units <- getUnit
    unittags <- getUnitTag
    let isStatBlock stmt = case stmt of
            [pdx| $what = @_ |] -> what `elem` units || what `elem` unittags
            _ -> False
        available = concatMap (fromMaybe [])
            [tech_equipment tech, tech_modules tech, tech_units tech]
    availmsg <- concatMapM (\what -> msgToPP . MsgTechEnables =<< getGameL10n what) available
    buildmsg <- concatMapM building (fromMaybe [] (tech_buildings tech))
    globalmsg <- fold <$> traverse (modifierMSG False "") (fromMaybe [] (tech_globalmod tech))
    statmsg <- concatMapM statBlock (filter isStatBlock (fromMaybe [] (tech_sortrest tech)))
    return $ availmsg ++ buildmsg ++ globalmsg ++ statmsg
    where
        -- A technology raises the level a building may be built to rather than
        -- simply making it available, so the level is worth saying.
        building scr = do
            let (mbuilding, rest) = extractStmt (matchLhsText "building") scr
                (mlevel, _) = extractStmt (matchLhsText "level") rest
            case mbuilding of
                Just [pdx| %_ = $what |] -> do
                    whatloc <- getGameL10n what
                    case mlevel of
                        Just [pdx| %_ = !level |] -> msgToPP (MsgTechEnablesBuilding whatloc level)
                        _ -> msgToPP (MsgTechEnables whatloc)
                _ -> return []
        -- The stats a technology improves are written under the unit or the class
        -- of units they apply to, which the game picks out in yellow.
        statBlock [pdx| $what = @scr |] = do
            whatloc <- Doc.oneLine <$> getGameL10n what
            modmsg <- fold <$> traverse (modifierMSG False "") scr
            return [plainLine ("'''" <> whatloc <> "'''") modmsg]
        statBlock stmt = preStatement stmt

-- | The value a tooltip gives for one of the arguments its text is written with,
-- ready to be written into that text.
locArg :: Monad m => GenericStatement -> PPT m (Maybe (Text, LocArg))
-- An argument can be a tooltip in its own right, written the same way.
locArg [pdx| $name = @scr |] = case extractStmt (matchLhsText "localization_key") scr of
    (Just [pdx| %_ = ?key |], rest) -> do
        inner <- HM.fromList . catMaybes <$> traverse locArg rest
        Just . (,) name . LocText <$> locKeyText inner key
    _ -> return Nothing
locArg [pdx| $name = !num |] = return (Just (name, LocNum num))
locArg [pdx| $name = ?val |] = Just . (,) name . LocText <$> locArgValue val
locArg _ = return Nothing

-- | Read one tooltip argument's value. Most of them name localization of their
-- own, some ask a formatter for text the game works out for itself, and the rest
-- are the game reading something out of its own state, where the script says how
-- to find it but not what it will say. Those last are left as written for a human
-- to fill in, except for a state's name, which we can look up.
locArgValue :: Monad m => Text -> PPT m Text
locArgValue val
    -- A promoted scope, e.g. "[70.GetName]".
    | Just inner <- T.stripPrefix "[" =<< T.stripSuffix "]" unquoted
        = case T.breakOn "." inner of
            (sid, _) | not (T.null sid), T.all isDigit sid
                -> getStateLoc (read (T.unpack sid))
            _ -> return (typewriterText unquoted)
    | otherwise = locKeyText HM.empty unquoted
    where unquoted = T.dropAround (== '"') val
