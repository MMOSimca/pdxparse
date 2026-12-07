{-|
Module      : HOI4.Handlers.Chunks
Description : Runs of statements that only make sense together

A dynamic modifier's variables written one after another, a series of
idea slots, or a run of blocks on the same state: 'chunkScript' draws each of
these together so that "HOI4.Common" can write it out as one thing.
-}
module HOI4.Handlers.Chunks (
        ScriptChunk (..)
    ,   chunkScript
    ,   ppIdeaSlotChunk
    ,   ppTooltipEffectChunk
    ,   ppDynModChunk
    ) where

import Control.Monad (foldM)
import Data.Foldable (fold)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.List (groupBy, nub, sortOn)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Abstract -- everything
import qualified Doc -- everything
import QQ -- everything
import SettingsTypes (concatMapM)

import {-# SOURCE #-} HOI4.Common (ppMany, ppOne)
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.Core (conditionsBody, msgToPP, plainLine, underLast, underLastWritten)
import HOI4.Handlers.Ideas (showIdea, shownIdea)
import HOI4.Handlers.Modifiers (modifierMSG, ppDynModBox)

-------------------------------------------------------
-- Runs of statements that only make sense together  --
-------------------------------------------------------

-- | How a run of variable writes changes the dynamic modifier behind them.
data DynModOp = DynModSet | DynModAdd | DynModSub deriving (Eq)

-- | An effect script, with the runs of statements that only say something
-- together pulled out of it.
data ScriptChunk
    = PlainStmt GenericStatement
    | DynModChunk [GenericStatement] [HOI4DynamicModifier] Bool [(Text, Double)]
      -- ^ The statements announcing which modifier is about to change, if
      --   any; the modifiers reading the variables written -- usually one, but
      --   script sometimes has several read the same ones, so that the country
      --   can swap one for another and keep what it has built up -- whether
      --   their values are set rather than added to, and the modifier keys
      --   affected with their new values.
    | IdeaSlotChunk GenericStatement [GenericStatement]
      -- ^ The tooltip announcing that a slot's ideas change, and the
      --   @show_ideas_tooltip@ statements naming the ideas it announces.
    | TooltipEffectChunk GenericStatement GenericScript
      -- ^ The tooltip saying in a sentence what a run of effects comes to,
      --   and the body of the @effect_tooltip@ standing for those effects.
    | HeadedChunk GenericStatement ScriptChunk
      -- ^ A tooltip whose text ends by announcing what comes next, and the
      --   tooltip and effects it announces.
    | AnnouncedChunk ScriptChunk GenericStatement
      -- ^ An @event_option_tooltip@, and whatever script writes just before
      --   it, under which the effects it stands for are listed.
    | StateChunk Text Lines
      -- ^ The states a run of scopes names, written out as one, and what the
      --   block every one of them holds comes to.

-- | Split a script into the chunks that are shown as a whole.
chunkScript :: Monad m => GenericScript -> PPT m [ScriptChunk]
chunkScript scr = chunkStates =<< chunkHeadings . chunkOptionTooltips . chunkIdeaSlots . chunkTooltipEffects =<< chunkDynModVars scr

-- | Group a tooltip that ends in a colon with the tooltip and
-- @effect_tooltip@ written right after it. Script writes the three where what
-- the effects come to only happens later or on some condition: the first
-- tooltip says when ("When the National Spirit is removed:"), and the pair
-- says what. The colon is the game's own way of saying the line heads what
-- follows it, and the pair is the one thing after it that is plainly written
-- to be read with it, so no more than that is stood under it.
chunkHeadings :: Monad m => [ScriptChunk] -> PPT m [ScriptChunk]
chunkHeadings (chunk : pair@(TooltipEffectChunk _ _) : rest)
    | Just tt@[pdx| custom_effect_tooltip = $key |] <- loneTooltip chunk = do
        heads <- T.isSuffixOf ":" . T.strip <$> getGameL10n key
        if heads then (HeadedChunk tt pair :) <$> chunkHeadings rest
                 else (chunk :) <$> chunkHeadings (pair : rest)
    where
        loneTooltip (PlainStmt stmt) = Just stmt
        -- A tooltip taken for one announcing a slot's ideas by its key
        -- ("remove_spirit_effect"), which went on to announce none.
        loneTooltip (IdeaSlotChunk stmt []) = Just stmt
        loneTooltip _ = Nothing
chunkHeadings (chunk : rest) = (chunk :) <$> chunkHeadings rest
chunkHeadings [] = return []

-- | Group a tooltip with the @effect_tooltip@ that follows it. Script writes
-- the pair where the game is to say in one sentence what a run of effects comes
-- to and then draw the effects under that sentence: the tooltip is the heading
-- for what follows it, not a line standing beside it. An @effect_tooltip@ with
-- no tooltip before it is left as the plain statement it was, since there is
-- nothing for its contents to be listed under.
chunkTooltipEffects :: [ScriptChunk] -> [ScriptChunk]
chunkTooltipEffects = reverse . foldl' addChunk []
    where
        addChunk chunks chunk = case chunk of
            PlainStmt [pdx| effect_tooltip = @scr |]
                | PlainStmt tt : rest <- chunks
                , isCustomTooltip tt -> TooltipEffectChunk tt scr : rest
            _ -> chunk : chunks
        isCustomTooltip [pdx| custom_effect_tooltip = %_ |] = True
        isCustomTooltip _ = False

-- | Group an @event_option_tooltip@ with what script writes just before it.
-- The tooltip stands for what picking an option of an event comes to, and
-- script writes it after the line that leads up to that: a tooltip announcing
-- the effects, or the firing of the event itself. The effects are that line's
-- to head, so they are listed under it rather than beside it. One with nothing
-- written before it is left as the plain statement it was, and its effects
-- stand in the list it is written in.
chunkOptionTooltips :: [ScriptChunk] -> [ScriptChunk]
chunkOptionTooltips = reverse . foldl' addChunk []
    where
        addChunk (before : rest) (PlainStmt opt@[pdx| event_option_tooltip = %_ |]) =
            AnnouncedChunk before opt : rest
        addChunk chunks chunk = chunk : chunks

-- | Present the tooltip announcing what a run of effects comes to as a heading,
-- with the effects it stands for under it. Where the tooltip has nothing to show
-- -- script spaces its blocks out with tooltips whose text is empty -- the
-- effects stand where the pair did, as an @effect_tooltip@ on its own does.
ppTooltipEffectChunk :: Monad m =>
    GenericStatement -> GenericScript -> PPT m Lines
ppTooltipEffectChunk tt scr = do
    -- Where the effects open by changing a dynamic modifier, the tooltip is
    -- the one announcing which modifier that is, as it would be had script
    -- written the changes right after it rather than inside the block, and
    -- the two are shown the way that is.
    announced <- chunkDynModVars (tt : scr)
    case announced of
        DynModChunk (_:_) _ _ _ : _ -> ppMany (tt : scr)
        _ -> do
            ttmsg <- ppOne tt
            underLast ttmsg <$> ppMany scr

-- | Group each run of consecutive state scopes that come to the same thing, so
-- that what befalls all of them is said once with the states named together,
-- the way the game says it.
--
-- What is compared is what the blocks come to, not how script writes them:
-- script often says a thing of several states in wording that differs in some
-- part the wiki does not show, and two states the wiki says the very same thing
-- of are worth naming together however differently they were written. Each
-- block is written out the once, here, and the run keeps what it came to.
--
-- A state scope standing on its own is left as the plain statement it was.
chunkStates :: Monad m => [ScriptChunk] -> PPT m [ScriptChunk]
chunkStates chunks = do
    quiet <- traverse saysNothing chunks
    concat <$> traverse chunkRun (groupBy alongside (zip chunks quiet))
    where
        -- What says nothing stands between two states without parting them:
        -- script spaces its blocks out with tooltips whose text is empty, and
        -- a run the game shows as one should not be broken up by a blank line
        -- that the wiki does not draw in the first place.
        alongside (one, _) (two, quiettwo) =
            isJust (stateScope one) && (quiettwo || isJust (stateScope two))
        chunkRun run = case mapMaybe (stateScope . fst) run of
            states@(_:_:_) -> traverse together . groupBy sameSaid =<< traverse said states
            _ -> return (map fst run)
        said (n, block) = do
            block_pp <- scope HOI4ScopeState (conditionsBody block)
            saidas <- imsg2doc block_pp
            return (n, Doc.doc2text saidas, block_pp)
        sameSaid (_, one, _) (_, two, _) = one == two
        together shared = do
            heading <- case [n | (n, _, _) <- shared] of
                [n] -> getStateLoc n
                ns -> return (Doc.doc2text (template "states" (map (T.pack . show) ns)))
            return (StateChunk heading (said_pp (head shared)))
        said_pp (_, _, block_pp) = block_pp
        stateScope (PlainStmt (Statement (IntLhs n) OpEq (CompoundRhs block))) = Just (n, block)
        stateScope _ = Nothing

-- | Whether a chunk comes to nothing a reader sees. Only the tooltips are asked,
-- since a tooltip with no text is how script spaces its blocks out and is the
-- one thing written to be seen and yet show nothing.
saysNothing :: Monad m => ScriptChunk -> PPT m Bool
saysNothing (PlainStmt stmt@[pdx| custom_effect_tooltip = %_ |]) = null <$> ppOne stmt
saysNothing (PlainStmt stmt@[pdx| tooltip = %_ |]) = null <$> ppOne stmt
saysNothing _ = return False

-- | Group each tooltip saying that ideas become available in (or leave) an
-- advisor or company slot with the @show_ideas_tooltip@ statements it heads, so
-- that the ideas can be listed under it. A tooltip that heads nothing is left
-- where it was, to be shown as the ordinary tooltip it is.
chunkIdeaSlots :: [ScriptChunk] -> [ScriptChunk]
chunkIdeaSlots = reverse . foldl' addChunk []
    where
        addChunk chunks chunk = case chunk of
            PlainStmt stmt
                | isSlotTooltip stmt -> IdeaSlotChunk stmt [] : chunks
                | isShownIdea stmt
                , IdeaSlotChunk tt ideas : rest <- chunks ->
                    IdeaSlotChunk tt (ideas ++ [stmt]) : rest
            _ -> chunk : chunks
        -- The slot a run of ideas belongs to is named by the tooltip's key, and
        -- the game keeps to @available_@ and @remove_@ for those.
        isSlotTooltip [pdx| custom_effect_tooltip = $key |] =
            any (`T.isPrefixOf` key) ["available_", "remove_"]
        isSlotTooltip _ = False
        isShownIdea [pdx| show_ideas_tooltip = $_ |] = True
        isShownIdea _ = False

-- | Present the tooltip announcing a change to an advisor or company slot as a
-- heading for the ideas it names, and those ideas under it. The trailing
-- newline that spaces the tooltip out in game is noise on the wiki, and so is
-- the @Custom effect tooltip:@ that an ordinary tooltip is labelled with: what
-- follows the heading says plainly enough that it is one.
ppIdeaSlotChunk :: forall m. Monad m =>
    GenericStatement -> [GenericStatement] -> PPT m Lines
ppIdeaSlotChunk [pdx| %_ = $key |] ideas@(_:_) = do
    loc <- T.strip <$> getGameL10n key
    -- Without a heading there is nothing for the ideas to be listed under.
    if T.null loc then concatMapM showIdea ideas else do
        -- An effect box is a block in its own right, so it stands beside the
        -- heading, while everything shown as a list item belongs under it --
        -- or under the box, where one has come between.
        shown <- traverse shownIdea ideas
        return (foldl' place [plainLine loc []] shown)
    where
        place said (Left box) = said ++ box
        place said (Right listed) = underLast said listed
ppIdeaSlotChunk tt ideas = concatMapM ppOne (tt : ideas)

-- | Split a script into chunks, grouping each run of consecutive statements
-- that write to the variables of one and the same dynamic modifier.
chunkDynModVars :: Monad m => GenericScript -> PPT m [ScriptChunk]
chunkDynModVars scr
    | not (any (isJust . dynModVarOp) scr) = return (map PlainStmt scr)
    | otherwise = do
        varTable <- dynModVarTable <$> getDynamicModifiers
        effects <- getScriptedEffects
        reverse <$> foldM (addChunk varTable effects) [] scr
    where
        addChunk table effects chunks stmt = case resolve table =<< dynModVarOp stmt of
            Nothing -> return (PlainStmt stmt : chunks)
            Just (dmods, key, isSet, val) -> case chunks of
                -- Sibling modifiers reading the same variables do not always
                -- read every one of them, and a run written as one is shown
                -- as one: it is the same modifier (whichever the country has)
                -- changing, so the run keeps every modifier it touches.
                DynModChunk tts dmods' isSet' mods : rest
                    | any (`elem` map dmodName dmods') (map dmodName dmods) && isSet' == isSet ->
                        return (DynModChunk tts (union dmods' dmods) isSet' (mods ++ [(key, val)]) : rest)
                -- The tooltip right before such a run is the game's way of
                -- announcing which modifier is about to change, so it goes
                -- with the run rather than standing on its own before it.
                _ -> do
                    (tts, rest) <- announcement effects chunks
                    return (DynModChunk tts dmods isSet [(key, val)] : rest)
        resolve table (op, var, val) = do
            (dmods, key) <- HM.lookup var table
            return (dmods, key, op == DynModSet, if op == DynModSub then negate val else val)
        union old new = sortOn dmodName $
            old ++ filter ((`notElem` map dmodName old) . dmodName) new
        -- The statements at the front of the chunks (which run backwards)
        -- that announce which modifier is about to change, in the order they
        -- were written, and the chunks left once they are taken off.
        --
        -- Where which modifier is changing depends on the state of the game
        -- -- the country has swapped one modifier for another reading the
        -- same variables, or has not -- script writes a tooltip for each case,
        -- under @if@ and @else@, or calls a scripted effect holding nothing
        -- but that chain. A tooltip with no text between the announcement and
        -- the run is only spacing, and is passed over.
        announcement effects chunks = case chunks of
            PlainStmt prev : rest
                | isCustomTooltip prev -> do
                    quiet <- saysNothing (PlainStmt prev)
                    if quiet then announcement effects rest else return ([prev], rest)
                | announces effects prev -> return $ case branch prev of
                    Just lhs | lhs /= "if" -> fromMaybe ([], chunks) (chain [prev] rest)
                    _ -> ([prev], rest)
            _ -> return ([], chunks)
        -- An @else@ is only an announcement along with the @if@ it belongs to.
        -- If the chain back to that has anything else in it, nothing is taken.
        chain sofar (PlainStmt prev : rest)
            | announces HM.empty prev, Just lhs <- branch prev =
                if lhs == "if" then Just (prev : sofar, rest) else chain (prev : sofar) rest
        chain _ _ = Nothing
        -- Whether a statement does nothing but say which modifier is about to
        -- change: a tooltip, a branch holding only those, or a call to a
        -- scripted effect holding only those.
        announces effects stmt = case stmt of
            [pdx| custom_effect_tooltip = %_ |] -> True
            [pdx| $_ = @scr |] | isJust (branch stmt) -> announcesAll (filter (not . isLimit) scr)
            [pdx| $name = yes |] | Just [pdx| %_ = @scr |] <- HM.lookup name effects
                -> announcesAll scr
            _ -> False
            where announcesAll body = not (null body) && all (announces HM.empty) body
        branch [pdx| $lhs = @_ |]
            | T.toLower lhs `elem` ["if", "else_if", "else"] = Just (T.toLower lhs)
        branch _ = Nothing
        isCustomTooltip [pdx| custom_effect_tooltip = %_ |] = True
        isCustomTooltip _ = False
        isLimit [pdx| limit = %_ |] = True
        isLimit _ = False

-- | Map each variable that a dynamic modifier reads a value from to the
-- modifiers reading it and the modifier key it supplies. The modifiers are
-- named in a settled order, since the table they come from has none.
dynModVarTable :: HashMap Text HOI4DynamicModifier -> HashMap Text ([HOI4DynamicModifier], Text)
dynModVarTable = HM.map settle . HM.fromListWith shared . concatMap entries . HM.elems
    where
        entries dmod = mapMaybe (entry dmod) (dmodEffects dmod)
        entry dmod [pdx| $key = $var |] = Just (var, ([dmod], key))
        entry _ _ = Nothing
        shared (dmods, key) (dmods', _) = (dmods ++ dmods', key)
        settle (dmods, key) = (sortOn dmodName dmods, key)

-- | Recognise an effect that writes a plain number to a single variable, i.e.
-- @add_to_variable = { some_var = 0.025 }@ or the @var@/@value@ spelling of it.
-- Anything more involved is left to the ordinary variable handler.
dynModVarOp :: GenericStatement -> Maybe (DynModOp, Text, Double)
dynModVarOp [pdx| $lhs = @scr |] = case theop of
        Nothing -> Nothing
        Just op -> case foldl' addLine (Nothing, Nothing, False) scr of
            (Just var, Just val, False) -> Just (op, var, val)
            _ -> Nothing
    where
        theop = case lhs of
            "set_variable" -> Just DynModSet
            "add_to_variable" -> Just DynModAdd
            "subtract_from_variable" -> Just DynModSub
            _ -> Nothing
        -- The third component flags anything unexpected in the statement.
        addLine acc@(mvar, mval, bad) stmt = case stmt of
            [pdx| var = ?v |]
                | isNothing mvar -> (Just v, mval, bad)
            [pdx| value = !n |]
                | isNothing mval -> (mvar, Just n, bad)
            [pdx| tooltip = %_ |] -> acc
            [pdx| $v = !n |]
                | isNothing mvar && isNothing mval -> (Just v, Just n, bad)
            _ -> (mvar, mval, True)
dynModVarOp _ = Nothing

-- | Present a run of writes to a dynamic modifier's variables as an effect box
-- listing what the modifier grants after the change.
--
-- Where several modifiers read the same variables, every one of them changes,
-- and no one of them can be the box's. Which of them the country has is a
-- matter of the game's state, and the announcement script writes before the
-- run is the game's own way of saying which under what conditions, so that
-- heads the changes instead. Failing one, the modifiers are named together.
ppDynModChunk :: forall m. Monad m =>
    [GenericStatement] -> [HOI4DynamicModifier] -> Bool -> [(Text, Double)] -> PPT m Lines
-- The box says which modifier it is, so the announcement would say it twice.
ppDynModChunk _ [dmod] isSet mods = do
    headmsg <- msgToPP $ if isSet then MsgSetDynamicModifier else MsgModifyDynamicModifier
    box <- ppDynModBox dmod (map modStmt mods)
    return (headmsg ++ box)
ppDynModChunk announcement dmods isSet mods = do
    headmsg <- if null announcement
        then do
            let names = nub [fromMaybe (dmodName dmod) (dmodLocName dmod) | dmod <- dmods]
                several = length names > 1
            msgToPP $ if isSet then MsgSetDynamicModifiers (namedTogether names) several
                               else MsgModifyDynamicModifiers (namedTogether names) several
        else concatMapM ppOne announcement
    modmsg <- fold <$> traverse (modifierMSG False "" . modStmt) mods
    -- The changes stand under the last line of the announcement -- the tooltip
    -- ending in "by:" -- which may itself stand under a branch, so that a lone
    -- change folds onto the line announcing it the way the wiki writes any
    -- heading over a single line.
    return (underLastWritten headmsg modmsg)

modStmt :: (Text, Double) -> GenericStatement
modStmt (key, val) = Statement (GenericLhs key []) OpEq (FloatRhs val)

-- | Names written as one list in running text, each picked out in bold. Two
-- modifiers can go by the same name -- one for each side of a civil war, say
-- -- and the name is worth saying once.
namedTogether :: [Text] -> Text
namedTogether names = case map bold (nub names) of
    [] -> ""
    [one] -> one
    several -> T.intercalate ", " (init several) <> " and " <> last several
    where bold name = "'''" <> name <> "'''"
