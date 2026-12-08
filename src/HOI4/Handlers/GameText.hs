{-|
Module      : HOI4.Handlers.GameText
Description : Statements written in the game's own words

A handler that has worked out what a statement says -- the country it names, the
number it compares, whether the script says @yes@ or @no@ -- hands those values
here along with the statement. If "HOI4.GameTextTable" has an entry for the
statement, what comes back is the line the game itself would show for it, filled
in the way the wiki writes things. If it has none, or the entry cannot be filled
in from what the handler knows, the handler's own message is written instead.

Which of a condition's wordings is wanted depends on whether it stands under a
@NOT@ (see 'getNegated'). A condition the script asks to hold is written as not
holding under a @NOT@, and one the script asks not to hold (@= no@) is written
as holding there.
-}
module HOI4.Handlers.GameText (
        Facts (..)
    ,   Comparison (..)
    ,   facts
    ,   holdsInContext
    ,   gameSentence
    ,   ownOr
    ,   ownOrScript
    ,   ownLines
    ,   prefixed
    ,   swapIconWords
    ) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import qualified Data.HashMap.Strict as HM
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

import Abstract -- everything
import qualified Doc
import MessageTools (ClauseShape (..))
import SettingsTypes (LocArg (..), LocColours (..))
import qualified SettingsTypes as S (formatOwnNumber)
import qualified HOI4.GameL10n as S

import HOI4.GameTextTable
import HOI4.Localization (fillLocScopes, getCountryName, getStateLoc)
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.Core (isClause, isThirdPerson, msgToPP, negationFallback, preStatement, underLast)

-- | Which way a statement compares a number, as its script is written: @>@,
-- @<@, and what each comes to under a @NOT@: "at least" and "at most". A
-- number compared with @=@ is 'Exactly', which has no words of the game's and
-- none at all under a @NOT@.
data Comparison = More | Less | AtLeast | AtMost | Exactly
    deriving (Eq, Show)

-- | What a handler worked out about a statement.
data Facts = Facts
    {   fcHolds :: Bool
        -- ^ Whether the script asks for the condition to hold: 'False' for
        -- @= no@.
    ,   fcCompare :: Maybe Comparison
        -- ^ For a comparison, which way the script compares.
    ,   fcValues :: [(Slot, LocArg)]
        -- ^ The values the handler worked out, written the way the wiki
        -- writes them.
    ,   fcIdeaSlot :: Maybe Text
        -- ^ For an idea, its category or advisor slot.
    ,   fcTarget :: Maybe Text
        -- ^ Which optional field the statement was written with, if any.
    }

-- | The facts of a condition that is to hold and compares nothing, given the
-- values that fill it in.
facts :: [(Slot, LocArg)] -> Facts
facts values = Facts True Nothing values Nothing Nothing

-- | Whether a condition the script asks to hold (or not to hold) comes out as
-- holding, given whether it stands under a @NOT@.
holdsInContext :: Monad m => Bool -> PPT m Bool
holdsInContext holds = (holds /=) <$> getNegated

-- | The statement in the game's words, where its entry can be filled in from
-- the facts, and the handler's own message where it cannot.
ownOr :: Monad m =>
    GenericStatement -> Facts -> ScriptMessage -> PPT m Lines
ownOr stmt fc msg = maybe (ownMessage fc msg) return =<< gameSentence stmt fc

-- | As 'ownOr', for a handler that may have no message of its own: one for a
-- statement the game-text table words in every form it takes. Where even the
-- game's words fail it -- its key gone from a mod's localization, which the
-- startup check reports -- the statement is written as script.
ownOrScript :: Monad m =>
    GenericStatement -> Facts -> Maybe ScriptMessage -> PPT m Lines
ownOrScript stmt fc (Just msg) = ownOr stmt fc msg
ownOrScript stmt fc Nothing = maybe (preStatement stmt) return =<< gameSentence stmt fc

-- | The handler's own message, which says its condition holds: written as it
-- stands where that is what is wanted, and denied where the condition is to be
-- written as not holding.
ownMessage :: Monad m => Facts -> ScriptMessage -> PPT m Lines
ownMessage fc = ownLines fc . msgToPP

-- | As 'ownMessage', for lines a handler writes out its own way: for a form of
-- the statement the game's wording says less than the handler does about.
ownLines :: Monad m =>
    Facts -> PPT m Lines -> PPT m Lines
ownLines fc render = do
    holding <- holdsInContext (fcHolds fc)
    written <- withNegated False render
    if holding then return written else negationFallback written

-- | The statement in the game's words, if it has an entry and the facts are
-- enough to fill that in.
gameSentence :: Monad m =>
    GenericStatement -> Facts -> PPT m (Maybe Lines)
gameSentence stmt given = do
    headed <- getThisIdentHeaded
    sentenceFromUnder headed stmt =<< withScopeCountry given

-- | As 'gameSentence', from facts that have had added to them what no handler
-- works out, and told whether the statement stands under a heading that
-- names the country or state it stands in. A line that would open with that
-- name again under such a heading -- "France: France leaves faction" -- is
-- written without it wherever the entry has words for that, so that it reads
-- on from the heading.
sentenceFromUnder :: Monad m =>
    Bool -> GenericStatement -> Facts -> PPT m (Maybe Lines)
sentenceFromUnder headed stmt fc = statementEntry stmt >>= \mentry -> case mentry of
    Nothing -> return Nothing
    Just e -> do
        negated <- getNegated
        weighing <- getInAIWeight
        case wanted negated weighing (gtWording e) of
            Nothing -> return Nothing
            Just (pick, _, signed) | headed -> do
                opens <- maybe (return False) opensWithScope =<< resolvePick signed pick
                unnamed <- if opens
                    then sentenceFromUnder False stmt fc { fcValues = filter (not . scopeSlot . fst) (fcValues fc) }
                    else return Nothing
                maybe (sentenceFromUnder False stmt fc) (return . Just) unnamed
            Just (pick, saysNot, signed) -> do
                -- A loss is said by its own words, of the number without its sign.
                let said = signed { fcValues =
                        [ (slot, LocNum (abs n)) | slot <- signSlots pick
                        , Just (LocNum n) <- [lookup slot (fcValues signed)], n < 0 ]
                        ++ fcValues signed }
                mtext <- maybe (return Nothing) (renderSentence said) =<< resolvePick signed pick
                case mtext of
                    Just (key, text) | not (T.null text) -> do
                        let shape = fromMaybe (shapeOf text) (gtShape e <|> headingShape (gtWording e))
                        said' <- msgToPP (MsgGameText key text saysNot shape)
                        under <- case gtWording e of
                            Listed _ listed -> concat <$> mapM (lineUnder said) listed
                            _ -> return []
                        return (Just (underLast said' under))
                    _ -> return Nothing
    where
        scopeSlot slot = slot `elem` [SlotScopeCountry, SlotScopeState]
        -- Whether the sentence's first word is the country or state the
        -- statement stands in.
        opensWithScope s = do
            mraw <- composedText S.getGameL10nRaw s
            return $ case T.stripPrefix "$" . T.stripStart . dropFlagMarkers =<< mraw of
                Just rest -> any (\(name, slot) -> scopeSlot slot && T.takeWhile (`notElem` ("|$" :: String)) rest == name) (allBinds s)
                Nothing -> False
        -- A line under the statement's own, where there is a value for its
        -- slot and its words can be filled in.
        lineUnder said (slot, pick)
            | isJust (lookup slot (fcValues said)) = do
                mtext <- maybe (return Nothing) (renderSentence said) =<< resolvePick said pick
                case mtext of
                    Just (key, text) | not (T.null (T.strip text)) ->
                        msgToPP (MsgGameText key (T.strip text) False (shapeOf text))
                    _ -> return []
            | otherwise = return []
        -- The wording wanted, and whether it is the one said of a condition
        -- that does not hold.
        wanted negated weighing wording = case wording of
            Polar holds fails ->
                let holding = fcHolds fc /= negated
                in (\pick -> (pick, not holding, fc)) <$> (if holding then holds else fails)
            Compare more less atLeast atMost -> do
                comparison <- fcCompare fc >>= inContext negated
                pick <- case comparison of
                    More -> Just more
                    Less -> Just less
                    AtLeast -> atLeast
                    AtMost -> atMost
                    Exactly -> Nothing
                return (pick, negated, fc)
            Counted slot more less atLeast atMost exactly -> do
                -- What an AI weight asks to be a number, it asks to be at
                -- least that number ('equalityWord').
                comparison <- fcCompare fc >>= inContext negated . atLeastWhere weighing
                let outright c = case c of
                        More -> more
                        Less -> less
                        AtLeast -> atLeast
                        AtMost -> atMost
                        Exactly -> exactly
                    -- The comparison next to it, and the whole number next
                    -- along that it says the same of.
                    nextTo c n = case c of
                        More -> Just (AtLeast, fromIntegral (floor n + 1 :: Integer))
                        Less -> Just (AtMost, fromIntegral (ceiling n - 1 :: Integer))
                        AtLeast -> Just (More, fromIntegral (ceiling n - 1 :: Integer))
                        AtMost -> Just (Less, fromIntegral (floor n + 1 :: Integer))
                        Exactly -> Nothing
                    moved = do
                        LocNum n <- lookup slot (fcValues fc)
                        (c, n') <- nextTo comparison (n :: Double)
                        pick <- outright c
                        return (pick, negated, fc { fcValues = (slot, LocNum n') : fcValues fc })
                ((\pick -> (pick, negated, fc)) <$> outright comparison) <|> moved
            Plain pick -> Just (pick, False, fc)
            -- Turning something off denies nothing: its line is no condition
            -- said not to hold.
            Toggle on off -> Just (if fcHolds fc then on else off, False, fc)
            Header pick -> Just (pick, False, fc)
            Listed pick _ -> Just (pick, False, fc)
            Prefix _ _ -> Nothing
        atLeastWhere weighing Exactly | weighing = AtLeast
        atLeastWhere _ comparison = comparison
        -- Not more than a number is at most that number, and so on round. Not
        -- exactly a number is nothing there are words for.
        inContext negated comparison
            | not negated = Just comparison
            | otherwise = case comparison of
                More -> Just AtMost
                Less -> Just AtLeast
                AtLeast -> Just Less
                AtMost -> Just More
                Exactly -> Nothing
        headingShape (Header _) = Just Heading
        headingShape _ = Nothing
        -- The slots a pick chooses between a gain and a loss by, wherever in it
        -- that choice is made.
        signSlots p = case p of
            BySign slot _ _ -> [slot]
            ByWord _ alts other -> concatMap (signSlots . snd) alts ++ signSlots other
            ByKnown _ known other -> signSlots known ++ signSlots other
            ByGiven _ given other -> signSlots given ++ signSlots other
            _ -> []

-- | The facts with what the statement stands in added to them, where that is
-- one country, one state or one special project that is known: something no
-- handler works out, since it is no part of the statement.
withScopeCountry :: Monad m => Facts -> PPT m Facts
withScopeCountry fc = do
    mident <- getThisIdent
    mproject <- getCurrentProject
    standsIn <- case mident of
        -- Only a country the script itself names: one we have worked out is
        -- good enough to put for a pronoun, which says where it came from,
        -- but not to write into a line that never mentioned it.
        Just (ScopeValTag tag) -> (\name -> [(SlotScopeCountry, LocText name)]) <$> getCountryName tag
        Just (ScopeValState n) -> (\name -> [(SlotScopeState, LocWiki name)]) <$> getStateLoc n
        _ -> return []
    return fc { fcValues = standsIn ++ [ (SlotScopeProject, LocText project) | Just project <- [mproject] ] ++ fcValues fc }

-- | The handler's own message for the statement, with the text the game puts in
-- front of such a line -- the "Not:" in front of a flag -- put in front of it.
prefixed :: Monad m =>
    GenericStatement -> Facts -> ScriptMessage -> PPT m Lines
prefixed stmt fc msg = statementEntry stmt >>= \mentry -> case mentry of
    Just e | Prefix holds fails <- gtWording e -> do
        holding <- holdsInContext (fcHolds fc)
        mpick <- maybe (return Nothing) (resolvePick fc) (if holding then holds else fails)
        mprefix <- maybe (return Nothing) (renderSentence fc) mpick
        case mprefix of
            Just (key, prefix) | not (T.null prefix) -> do
                own <- T.strip <$> messageText msg
                msgToPP (MsgGameText key (prefix <> " " <> own) (not holding)
                            (fromMaybe Standalone (gtShape e)))
            _ -> ownMessage fc msg
    _ -> ownMessage fc msg

-- | A statement's entry in the table, by the name it is written with. Only the
-- statement being written out has one ('getDispatched'): a field of another
-- statement's block that a handler hands on is not the statement whose name it
-- happens to share.
statementEntry :: Monad m => GenericStatement -> PPT m (Maybe GameTextEntry)
statementEntry (Statement (GenericLhs label _) _ _) = do
    dispatched <- getDispatched
    let name = T.toLower label
    return $ if dispatched == Just name then HM.lookup name gameTextTable else Nothing
statementEntry _ = return Nothing

-- | The sentence a pick comes to for the statement in hand.
resolvePick :: Monad m => Facts -> Pick -> PPT m (Maybe Sentence)
resolvePick _ (Fixed s) = return (Just s)
resolvePick _ (ByScope alts other) = do
    mscope <- getCurrentScope
    return $ (mscope >>= \sc -> lookup sc alts) <|> other
resolvePick fc (ByIdeaSlot alts other) =
    return . Just $ fromMaybe other (lookupNamed (fcIdeaSlot fc) alts)
resolvePick fc (ByTarget alts other) =
    return . Just $ fromMaybe other (lookupNamed (fcTarget fc) alts)
resolvePick fc (ByNumber slot alts other) =
    return . Just $ fromMaybe other (numbered =<< lookup slot (fcValues fc))
    where
        numbered (LocNum n) = lookup n alts
        numbered _ = Nothing
resolvePick fc (ByWord slot alts other) = resolvePick fc $ case lookup slot (fcValues fc) of
    Just (LocText word) -> fromMaybe other (lookup (T.toLower word) alts)
    _ -> other
resolvePick fc (BySign slot gain loss) = return . Just $ case lookup slot (fcValues fc) of
    Just (LocNum n) | n < 0 -> loss
    _ -> gain
resolvePick fc (ByKnown slot known other) =
    resolvePick fc (if isJust (lookup slot (fcValues fc)) then known else other)
resolvePick fc (ByGiven slot given other) = resolvePick fc $ case lookup slot (fcValues fc) of
    Just (LocNum _) -> given
    _ -> other

-- | Look a name up among alternatives, whatever its case.
lookupNamed :: Maybe Text -> [(Text, a)] -> Maybe a
lookupNamed mname alts = do
    name <- mname
    lookup (T.toLower name) [ (T.toLower n, a) | (n, a) <- alts ]

-- | A sentence filled in: its key, and the line. 'Nothing' where one of its keys
-- is not in the localization and we have no text of our own for it, or where
-- the facts leave one of its placeholders without a value, since a line with a
-- gap in it says less than the handler's own message would.
renderSentence :: Monad m =>
    Facts -> Sentence -> PPT m (Maybe (Text, Text))
renderSentence fc s = do
    mraw <- composedText S.getGameL10nRaw s
    let binds = allBinds s
        bound = [ (name, value) | (name, slot) <- binds, Just value <- [slotValue slot] ]
    case mraw of
        Just raw | length bound == length binds -> do
            scoped <- fillLocScopes (swapIconWords (allIcons s) (dropFlagMarkers raw))
            text <- S.handleLocFormatArgsWith SentenceColours (HM.fromList bound) scoped
            -- What the game picks out in colour, the wiki picks out in bold.
            return (Just (sKey s, tidy (wikifyLocColours text)))
        _ -> return Nothing
    where
        slotValue (SlotNumberAs format) = numberAs format <$> lookup SlotNumber (fcValues fc)
        slotValue slot = lookup slot (fcValues fc)
        -- The number goes in already written, leaving the placeholder only its
        -- colour to give it.
        numberAs format (LocNum n) = LocText (S.formatOwnNumber format n)
        numberAs _ value = value

-- | How a line of the game's reads, told from its words: as something its
-- subject does or is where it opens with a verb that says so, and as complete
-- in itself otherwise.
shapeOf :: Text -> ClauseShape
shapeOf text
    | isClause text && isThirdPerson text = Predicate
    | otherwise = Standalone

-- | Tidy a line of the game's for the wiki. Its closing full stop goes, as the
-- wiki's lines have none; its line breaks are written the way the wiki writes
-- them; and a run of spaces left where a value went comes to one.
tidy :: Text -> Text
tidy = collapse . Doc.nl2br . dropFullStop . T.strip
    where
        dropFullStop t = case T.unsnoc t of
            Just (rest, '.') | not ("." `T.isSuffixOf` rest) -> T.stripEnd rest
            _ -> t
        collapse = T.intercalate " " . filter (not . T.null) . T.splitOn " "

-- | Take out the marks the game puts in front of a country's name to draw its
-- flag, written @\@$TAG$@. The wiki's flag template draws the flag along with
-- the name that follows.
dropFlagMarkers :: Text -> Text
dropFlagMarkers t = case T.breakOn "@$" t of
    (before, rest)
        | T.null rest -> before
        | otherwise ->
            let (name, after) = T.breakOn "$" (T.drop 2 rest)
            in if T.null after || T.null name || not (T.all isNameChar name)
                then before <> "@" <> dropFlagMarkers (T.drop 1 rest)
                else before <> dropFlagMarkers (T.drop 1 after)
    where isNameChar c = isAlphaNum c || c == '_'

-- | Show each of the given words as its icon wherever the text names it outside
-- a placeholder. The game names a stat in words where the wiki draws its icon,
-- so "Political Power: $VAL$" is written "{{icon|Political Power|1}}: $VAL$". A
-- colour the game put round the word alone goes along with it, the icon being
-- mark enough.
swapIconWords :: [(Text, Text)] -> Text -> Text
swapIconWords icons text = foldl swap text icons
    where
        swap t (word, term) = T.intercalate "$"
            [ if even i then replaceWord word ("{{icon|" <> term <> "|1}}") part else part
            | (i, part) <- zip [0 :: Int ..] (T.splitOn "$" t) ]

-- | Replace every use of a word in a piece of text, as a whole word and whatever
-- its case.
replaceWord :: Text -> Text -> Text -> Text
replaceWord word replacement = go
    where
        len = T.length word
        lowerWord = T.toLower word
        go t = case T.breakOn lowerWord (T.toLower t) of
            (pre, rest)
                | T.null rest -> t
                | otherwise ->
                    let i = T.length pre
                        before = T.take i t
                        after = T.drop (i + len) t
                        -- Lowercasing can shift what is where, so only trust the
                        -- position if the word is really there in the original.
                        found = T.toLower (T.take len (T.drop i t)) == lowerWord
                    in if found && startsWord before && endsWord after
                        then case (colourOpened before, T.stripPrefix "§!" after) of
                            (Just outside, Just closed) -> outside <> replacement <> go closed
                            _ -> before <> replacement <> go after
                        else T.take (i + 1) t <> go (T.drop (i + 1) t)
        -- A colour code just in front of the word counts as a word boundary.
        startsWord before = case T.unsnoc before of
            Nothing -> True
            Just (_, c) -> not (isWordChar c) || isJust (colourOpened before)
        endsWord after = maybe True (not . isWordChar . fst) (T.uncons after)
        -- What comes before a colour code the text ends with, if it ends with one.
        colourOpened before = case T.unsnoc before of
            Just (rest, c) | isAlphaNum c, Just (outside, '§') <- T.unsnoc rest -> Just outside
            _ -> Nothing
        isWordChar c = isAlphaNum c || c == '_'
