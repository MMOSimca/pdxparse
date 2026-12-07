{-|
Module      : HOI4.Handlers.Generic
Description : Handlers parameterized by message rather than by statement

A localized atom, a number, a comparison, a flag, a yes or no, a text and
value pair: these shapes cover most of the script, and the handler table in
"HOI4.Common" pairs each with the message its statement wants.
-}
module HOI4.Handlers.Generic (
        withLocAtom'
    ,   withLocAtom
    ,   withLocAtomName
    ,   withLookupAtom
    ,   tabledLookupAtom
    ,   withLocAtomCompound
    ,   withLocAtomKey
    ,   withLocAtomIcon
    ,   withState
    ,   withNonlocAtom
    ,   numeric
    ,   numericOrVar
    ,   tabledNumeric
    ,   tabledNumericOrVar
    ,   numericCompare
    ,   numericCompareCompound
    ,   numericCompareCompoundLoc
    ,   tabledCompareCompoundLoc
    ,   withFlag
    ,   withBool
    ,   tabledStartResistance
    ,   tabledLocAtom'
    ,   tabledLocAtom
    ,   tabledBlock
    ,   BlockLookups (..)
    ,   tabledState
    ,   tabledFlag
    ,   tabledBool
    ,   tabledAlways
    ,   tabledLocAtomIcon
    ,   tabledTextAtom
    ,   tabledCompare
    ,   tabledCompared
    ,   tabledProvince
    ,   tabledUnlessNo
    ,   numericIcon
    ,   numericIconLoc
    ,   tabledIconLoc
    ,   numericLoc
    ,   TextValue (..)
    ,   parseTV
    ,   textValue
    ,   textValueCompare
    ,   tabledTextValueCompare
    ,   withNonlocTextValue
    ,   ValueValue (..)
    ,   parseVV
    ,   valueValue
    ,   withProvince
    ,   TextAtom (..)
    ,   parseTA
    ,   textAtom
    ,   textAtomKey
    ,   simpleEffectNum
    ,   simpleEffectAtom
    ,   withMaybelocAtom2
    ,   withRegion
    ) where

import Data.Char (isUpper, toLower)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (formatDays, typewriterText)
import ParseWarnings (ParseWarning (..), warn)
import QQ -- everything
import SettingsTypes (LocArg (..))
import StatementUtils -- everything

import HOI4.GameTextTable (Field (..), FieldKind (..), Slot (..), TraitSort)
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.Core (msgToPP, preMessage, preStatement, preStatementText', underLast)
import HOI4.Handlers.GameText (Comparison (..), Facts (..), facts, gameSentence, ownOr, ownOrScript)

-- | Generic handler for a statement whose RHS is a localizable atom.
-- with the ability to transform the localization key
withLocAtom' :: Monad m =>
    (Text -> ScriptMessage) -> (Text -> Text) -> StatementHandler m
withLocAtom' = locAtom . Just

-- | Generic handler for a statement whose RHS is a localizable atom.
withLocAtom :: Monad m =>
    (Text -> ScriptMessage)
    -> GenericStatement -> PPT m Lines
withLocAtom msg = withLocAtom' msg id

-- | As 'withLocAtom'', for a statement the game-text table words in every form
-- it takes, which so needs no message of its own.
tabledLocAtom' :: Monad m => (Text -> Text) -> StatementHandler m
tabledLocAtom' = locAtom Nothing

-- | As 'withLocAtom', for a statement the game-text table words in every form.
tabledLocAtom :: Monad m => StatementHandler m
tabledLocAtom = tabledLocAtom' id

-- The name fills in the game's wording for the statement, where it has one.
locAtom :: Monad m =>
    Maybe (Text -> ScriptMessage) -> (Text -> Text) -> StatementHandler m
locAtom mmsg xform stmt@[pdx| %_ = ?key |] = do
    loc <- getGameL10n (xform key)
    ownOrScript stmt (facts [(SlotName, LocText loc)]) (($ loc) <$> mmsg)
locAtom _ _ stmt = preStatement stmt

-- | Handler for a statement written as a block of fields, which the game-text
-- table words in every form: each field's value is written the way its kind
-- says and fills the slot of the field's name. A value written bare, with no
-- block round it, is the one field such a value stands for, where the
-- statement has one.
--
-- A field the entry does not know of is noted and otherwise passed over. A
-- field whose value cannot be read as its kind leaves the statement written as
-- script, as does a sentence that wants a field the script left out.
tabledBlock :: forall m. Monad m => BlockLookups m -> Maybe Text -> [Field] -> StatementHandler m
tabledBlock look _ fields stmt@[pdx| %_ = @scr |] = do
    read'd <- readFields "" fields scr
    case read'd of
        Just parts -> do
            let fc = facts (concatMap fst parts ++ leftOn)
            said <- ownOrScript stmt fc { fcCompare = listToMaybe (mapMaybe snd parts) } Nothing
            under <- (++) <$> traitsUnder look fields scr <*> modifiersUnder look fields scr
            return (underLast said under)
        Nothing -> preStatement stmt
    where
        -- A flag that is on unless the block says otherwise.
        leftOn = [ (SlotField name, LocText "")
                 | Field name FieldFlagOn <- fields, not (any (matchLhsText name) scr) ]
        -- Each field's values, under the names of the blocks it stands in.
        readFields :: Text -> [Field] -> GenericScript -> PPT m (Maybe [([(Slot, LocArg)], Maybe Comparison)])
        readFields within known block = fmap concat . sequence <$> mapM (readField within known) block
        readField :: Text -> [Field] -> GenericStatement -> PPT m (Maybe [([(Slot, LocArg)], Maybe Comparison)])
        readField within known inner = case [ f | f <- known, matchLhsText (fName f) inner ] of
            Field name FieldCompared : _ -> return (return <$> comparedValue (SlotField (within <> name)) inner)
            Field name (FieldBlock its) : _ -> case inner of
                [pdx| %_ = @block |] -> readFields (within <> name <> ".") its block
                _ -> return Nothing
            Field name FieldParty : _ -> case inner of
                [pdx| %_ = ?key |] -> (\icon -> Just [([(SlotField (within <> name), LocWiki icon)], Nothing)]) <$> blParty look key
                _ -> return Nothing
            Field _ (FieldAs name kind) : _ -> valued <$> fieldValue look (Field (within <> name) kind) inner
            Field name kind : _ -> valued <$> fieldValue look (Field (within <> name) kind) inner
            [] | any ((== "*") . fName) known -> return (Just [])
               | otherwise -> warn (UnknownSection "a statement written as a block of fields" inner) (return (Just []))
        valued = fmap (\values -> [(values, Nothing)])
tabledBlock look (Just bare) fields stmt
    | f : _ <- [ f | f <- fields, fName f == bare ] = do
        mvalues <- fieldValue look f stmt
        case mvalues of
            Just values -> do
                said <- ownOrScript stmt (facts values) Nothing
                under <- case (fKind f, stmt) of
                    (FieldTrait sort, [pdx| %_ = ?key |]) -> blTraits look sort key
                    _ -> return []
                return (underLast said under)
            Nothing -> preStatement stmt
tabledBlock _ _ _ stmt = preStatement stmt

-- | What reading a block takes that only the modules built on this one can look
-- up.
data BlockLookups m = BlockLookups
    {   blTraits :: TraitSort -> Text -> PPT m Lines
        -- ^ What a trait grants, written out.
    ,   blParty :: Text -> PPT m Text
        -- ^ The icon the wiki draws an ideology's party with.
    ,   blBelief :: Text -> PPT m Text
        -- ^ The icon the wiki draws an ideology with, as a belief.
    ,   blFocus :: Text -> PPT m (Maybe Text)
        -- ^ A national focus as the wiki names one in a line, if it is known.
    ,   blDecision :: Text -> PPT m Text
        -- ^ A decision or mission as a link to it under its name.
    ,   blDecisionModifiers :: Text -> PPT m Lines
        -- ^ What a decision grants while it runs, written out.
    }

-- What the decision a block names grants while it runs, where the block asks
-- for that to be shown.
modifiersUnder :: Monad m => BlockLookups m -> [Field] -> GenericScript -> PPT m Lines
modifiersUnder look fields block
    | or [ T.toLower yn == "yes"
         | inner@[pdx| %_ = ?yn |] <- block, Field name FieldShowsModifiers <- fields, matchLhsText name inner ]
    = concat <$> sequence
        [ blDecisionModifiers look key
        | inner <- block, Field name FieldDecision <- fields, matchLhsText name inner
        , [pdx| %_ = ?key |] <- [inner] ]
    | otherwise = return []

-- What the traits a block names grant, each in turn.
traitsUnder :: Monad m => BlockLookups m -> [Field] -> GenericScript -> PPT m Lines
traitsUnder look fields block = concat <$> sequence
    [ blTraits look sort key
    | inner <- block, Field name (FieldTrait sort) <- fields, matchLhsText name inner
    , [pdx| %_ = ?key |] <- [inner] ]

-- The number a script constant stands for, or the name as it is written where
-- it is no constant's.
constantOr :: Monad m => Text -> PPT m LocArg
constantOr name = maybe (LocWiki (typewriterText name)) LocNum <$> constantValue name

-- | As 'withProvince', for a statement the game-text table words.
tabledProvince :: Monad m => StatementHandler m
tabledProvince stmt@[pdx| %_ = !provid |] = do
    shown <- getProvinceLoc provid
    ownOrScript stmt (facts [(SlotName, LocWiki shown)]) Nothing
tabledProvince stmt = preStatement stmt

-- | As 'rhsYesOrScope', for a statement the game-text table words: it says the
-- same whatever it is written with, a scope as well as @yes@, and nothing at
-- all written @no@.
tabledUnlessNo :: Monad m => StatementHandler m
tabledUnlessNo stmt@[pdx| %_ = ?rhs |]
    | T.toLower rhs /= "no" = ownOrScript stmt (facts []) Nothing
    | otherwise = return []
tabledUnlessNo stmt = preStatement stmt

-- | Handler for a statement that compares a number, or a variable holding one,
-- which the game-text table words whichever way it is compared.
tabledCompared :: Monad m => StatementHandler m
tabledCompared stmt = case comparedValue SlotNumber stmt of
    Just (values, comparison) -> ownOrScript stmt (facts values) { fcCompare = comparison } Nothing
    Nothing -> preStatement stmt

-- The number a statement compares something with, and which way it compares it.
comparedValue :: Slot -> GenericStatement -> Maybe ([(Slot, LocArg)], Maybe Comparison)
comparedValue slot (Statement _ op rhs) = do
    value <- case rhs of
        (floatRhs -> Just n) -> Just (LocNum n)
        GenericRhs var [] -> Just (LocWiki (typewriterText var))
        GenericRhs tag [var] -> Just (LocWiki (typewriterText (tag <> ":" <> var)))
        _ -> Nothing
    return ([(slot, value)], Just (case op of
        OpGT -> More
        OpLT -> Less
        OpEq -> Exactly))
comparedValue _ _ = Nothing

-- What a field's value fills its slot with, where it reads as the field's kind.
fieldValue :: Monad m => BlockLookups m -> Field -> GenericStatement -> PPT m (Maybe [(Slot, LocArg)])
fieldValue _ (Field _ FieldUnsaid) _ = return (Just [])
fieldValue _ (Field _ FieldShowsModifiers) [pdx| %_ = ?yn |]
    | T.toLower yn `elem` ["yes", "no"] = return (Just [])
fieldValue look (Field name FieldFlagOn) stmt = fieldValue look (Field name FieldFlag) stmt
fieldValue _ (Field _ FieldNameOrAll) [pdx| %_ = ?key |]
    | T.toLower key == "all" = return (Just [])
fieldValue look (Field name FieldNumberOrAll) stmt = case stmt of
    [pdx| %_ = ?key |] | T.toLower key == "all" -> return (Just [])
    _ -> fieldValue look (Field name FieldNumber) stmt
fieldValue look (Field _ (FieldAs name kind)) stmt = fieldValue look (Field name kind) stmt
fieldValue _ (Field _ FieldFlag) [pdx| %_ = ?yn |]
    | T.toLower yn == "no" = return (Just [])
-- A pronoun stands for whichever party rules, which no one icon shows.
fieldValue _ (Field _ FieldIdeology) [pdx| %_ = ?key |]
    | isPronoun key = return (Just [])
fieldValue look (Field name kind) stmt = fmap (\value -> [(SlotField name, value)]) <$> case (kind, stmt) of
    (FieldFocus, [pdx| %_ = ?key |]) -> fmap LocWiki <$> blFocus look key
    (FieldDecision, [pdx| %_ = ?key |]) -> Just . LocWiki <$> blDecision look key
    (FieldIdeology, [pdx| %_ = ?key |]) -> Just . LocWiki <$> blBelief look key
    (FieldCountry, [pdx| %_ = $vartag:$var |]) -> fmap LocWiki <$> eflag (Just HOI4Country) (Right (vartag, var))
    (FieldCountry, [pdx| %_ = ?who |]) -> do
        whoflag <- flagText (Just HOI4Country) who
        return (Just (LocWiki (whoflag <> "<!-- " <> who <> " -->")))
    (FieldState, [pdx| %_ = $vartag:$var |]) -> fmap LocWiki <$> eGetState (Right (vartag, var))
    (FieldState, [pdx| %_ = !stateid |]) -> Just . LocWiki <$> getStateLoc stateid
    (FieldState, [pdx| %_ = $var |]) -> fmap LocWiki <$> eGetState (Left var)
    -- Script that writes text where a key belongs has it shown as written,
    -- placeholders and all: it is no localization to fill in.
    (FieldName, [pdx| %_ = ?key |]) -> Just . LocText . fromMaybe key <$> getGameL10nIfPresent key
    (FieldScriptName, [pdx| %_ = ?key |]) -> return (Just (LocWiki (typewriterText key)))
    (FieldText, [pdx| %_ = ?text |]) -> return (Just (LocText text))
    (FieldCharacter, [pdx| %_ = ?key |]) -> Just . LocText <$> getCharacterName key
    (FieldTrait _, [pdx| %_ = ?key |]) -> Just . LocText . Doc.oneLine <$> getGameL10n key
    (FieldProvince, [pdx| %_ = !provid |]) -> Just . LocWiki <$> getProvinceLoc provid
    (FieldBuilding, [pdx| %_ = ?key |]) -> Just . LocWiki <$> buildingIcon key
    (FieldResource, [pdx| %_ = ?key |]) -> return (Just (LocWiki (iconText key)))
    (FieldIcon, [pdx| %_ = ?key |]) -> return (Just (LocWiki (iconText key)))
    (FieldNameIcon, [pdx| %_ = ?key |]) -> Just . LocWiki . iconText <$> getGameL10n key
    (FieldNames, [pdx| %_ = @items |]) -> do
        names <- mapM getGameL10n [ key | StatementBare (GenericLhs key []) <- items ]
        return (Just (LocText (T.intercalate ", " names)))
    (FieldEvent, [pdx| %_ = ?eid |]) -> do
        title <- eventLink eid . fromMaybe eid =<< getEventTitle eid
        return (Just (LocWiki ("''\x201C" <> title <> "\x201D''")))
    (FieldYesNo, [pdx| %_ = ?yn |])
        | T.toLower yn `elem` ["yes", "no"] -> return (Just (LocText (T.toLower yn)))
    (FieldRegion, [pdx| %_ = !regionid |]) -> Just . LocWiki <$> getRegionLoc regionid
    (FieldRegion, [pdx| %_ = ?var |]) -> return (Just (LocWiki (typewriterText var)))
    (FieldDays, [pdx| %_ = !n |])
        | n <= 0 -> return (Just (LocNum 0))
        | otherwise -> return (Just (LocText (formatDays n)))
    (FieldDays, [pdx| %_ = $vartag:$var |]) -> return (Just (LocWiki (typewriterText (vartag <> ":" <> var))))
    (FieldDays, [pdx| %_ = $var |]) -> return (Just (LocWiki (typewriterText var)))
    (FieldNumber, [pdx| %_ = !n |]) -> return (Just (LocNum n))
    (FieldNumber, [pdx| %_ = $vartag:$var |]) -> Just <$> constantOr (vartag <> ":" <> var)
    (FieldNumber, [pdx| %_ = $var |]) -> Just <$> constantOr var
    (FieldNameOrAll, [pdx| %_ = ?key |]) -> Just . LocText <$> getGameL10n key
    (FieldFlag, [pdx| %_ = ?yn |])
        | T.toLower yn == "yes" -> return (Just (LocText ""))
    _ -> return Nothing

-- | As 'withLocAtom', localizing the @_name@ key of the atom given.
withLocAtomName :: Monad m =>
    (Text -> ScriptMessage) -> StatementHandler m
withLocAtomName msg = withLocAtom' msg (<> "_name")

-- | Generic handler for a statement whose RHS is an atom run through the given
-- monadic lookup: a character's name, a wiki link, an organization's name.
withLookupAtom :: Monad m =>
    (Text -> PPT m Text) -> (Text -> ScriptMessage) -> StatementHandler m
withLookupAtom look msg stmt@[pdx| %_ = ?key |] = do
    -- What the lookup gives fills the game's words where the game-text table
    -- has an entry for the statement.
    shown <- look key
    ownOr stmt (facts [(SlotName, LocText shown)]) (msg shown)
withLookupAtom _ _ stmt = preStatement stmt

-- | As 'withLookupAtom', for a statement the game-text table words in every
-- form: what the lookup gives goes into the game's wording as it is, links,
-- comments and all.
tabledLookupAtom :: Monad m => (Text -> PPT m Text) -> StatementHandler m
tabledLookupAtom look stmt@[pdx| %_ = ?key |] = do
    shown <- look key
    ownOrScript stmt (facts [(SlotName, LocWiki shown)]) Nothing
tabledLookupAtom _ stmt = preStatement stmt

withLocAtomCompound :: Monad m =>
    (Text -> ScriptMessage)
        -> StatementHandler m
withLocAtomCompound msg stmt@[pdx| %_ = %rhs |] = case rhs of
    CompoundRhs [scr] -> withLocAtom msg scr
    _ -> preStatement stmt
withLocAtomCompound _ stmt = preStatement stmt

-- | Generic handler for a statement whose RHS is a localizable atom.
-- with the ability to transform the localization key and also need the key itself
withLocAtomKey' :: Monad m =>
    (Text -> Text -> ScriptMessage) -> (Text -> Text) -> StatementHandler m
withLocAtomKey' msg xform [pdx| %_ = ?key |]
    = msgToPP . msg key =<< getGameL10n (xform key)
withLocAtomKey' _ _ stmt = preStatement stmt

-- | Generic handler for a statement whose RHS is a localizable atom.
-- and need to use the
withLocAtomKey :: Monad m =>
    (Text -> Text -> ScriptMessage)
    -> GenericStatement -> PPT m Lines
withLocAtomKey msg = withLocAtomKey' msg id

-- | Generic handler for a statement whose RHS is a localizable atom, where we
-- also need an icon.
withLocAtomAndIcon :: Monad m =>
    Text -- ^ icon name - see
         -- <https://www.hoi4wiki.com/Template:Icon Template:Icon> on the wiki
        -> Bool
        -> (Text -> Text -> ScriptMessage)
        -> StatementHandler m
withLocAtomAndIcon iconkey _ msg stmt@[pdx| %_ = $vartag:$var |] = do
    mtagloc <- tagged vartag var
    case mtagloc of
        Just tagloc -> msgToPP $ msg (iconText iconkey) tagloc
        Nothing -> preStatement stmt
withLocAtomAndIcon iconkey lockey msg [pdx| %_ = ?key |]
    = do what <- Doc.doc2text <$> allowPronoun Nothing (fmap Doc.strictText . getGameL10n) key
         -- The icon template reads its key either way round, and asked for the
         -- term as well it writes it with the capitals the key was given, so a
         -- localized name goes in as it is written rather than folded down.
         lociconkey <- if lockey then getGameL10n iconkey else return iconkey
         msgToPP $ msg (iconText lociconkey) what
withLocAtomAndIcon _ _ _ stmt = preStatement stmt

-- | Generic handler for a statement whose RHS is a localizable atom that
-- corresponds to an icon.
withLocAtomIcon :: Monad m =>
    (Text -> Text -> ScriptMessage)
        -> Bool
        -> StatementHandler m
withLocAtomIcon msg lockey stmt@[pdx| %_ = ?key |]
    = withLocAtomAndIcon key lockey msg stmt
withLocAtomIcon _ _ stmt = preStatement stmt

withState :: Monad m =>
    (Text -> ScriptMessage)
        -> StatementHandler m
withState = stateAtom . Just

-- | As 'withState', for a statement the game-text table words in every form.
tabledState :: Monad m => StatementHandler m
tabledState = stateAtom Nothing

stateAtom :: Monad m =>
    Maybe (Text -> ScriptMessage) -> StatementHandler m
stateAtom mmsg stmt@[pdx| %_ = $vartag:$var |] = do
    mtagloc <- eGetState (Right (vartag, var))
    case mtagloc of
        Just tagloc -> ownOrScript stmt (inState tagloc) (($ tagloc) <$> mmsg)
        Nothing -> preStatement stmt
stateAtom mmsg stmt@[pdx| %_ = $var |] = do
    mtagloc <- eGetState (Left var)
    case mtagloc of
        Just tagloc -> ownOrScript stmt (inState tagloc) (($ tagloc) <$> mmsg)
        Nothing -> preStatement stmt
stateAtom mmsg stmt@[pdx| %_ = !stateid |] = do
    tagloc <- getStateLoc stateid
    ownOrScript stmt (inState tagloc) (($ tagloc) <$> mmsg)
stateAtom _ stmt = preStatement stmt

-- | The facts of a statement naming a state, which fills in the state in the
-- game's wording for it: the state as the wiki writes it.
inState :: Text -> Facts
inState loc = facts [(SlotState, LocWiki loc)]

-- As withLocAtom but no l10n.
-- | As 'withLocAtomIcon' with the icon named by the atom's localized name, for
-- a statement the game-text table words in every form: the icon goes into the
-- game's wording where the name would.
tabledLocAtomIcon :: Monad m => StatementHandler m
tabledLocAtomIcon stmt@[pdx| %_ = $vartag:$var |] = do
    mtagloc <- tagged vartag var
    case mtagloc of
        Just tagloc -> ownOrScript stmt (facts [(SlotName, LocWiki tagloc)]) Nothing
        Nothing -> preStatement stmt
tabledLocAtomIcon stmt@[pdx| %_ = ?key |] = do
    name <- getGameL10n key
    ownOrScript stmt (facts [(SlotName, LocWiki (iconText name))]) Nothing
tabledLocAtomIcon stmt = preStatement stmt

withNonlocAtom :: Monad m => (Text -> ScriptMessage) -> StatementHandler m
withNonlocAtom msg [pdx| %_ = ?text |] = msgToPP $ msg text
withNonlocAtom _ stmt = preStatement stmt

-- TODO (if necessary): allow operators other than = and pass them to message
-- handler
-- | Handler for numeric statements.
numeric :: Monad m =>
    (Double -> ScriptMessage)
        -> StatementHandler m
numeric msg [pdx| %_ = !n |] = msgToPP $ msg n
numeric _ stmt = msgToPP . MsgUnread $ preStatementText' stmt

-- | As 'numeric', for statements script also writes with a variable holding the
-- number instead of the number itself.
numericOrVar :: Monad m =>
    (Double -> ScriptMessage)
        -> (Text -> ScriptMessage)
        -> StatementHandler m
numericOrVar msg _ [pdx| %_ = !n |] = msgToPP $ msg n
numericOrVar _ msgvar [pdx| %_ = $vartag:$var |] = msgToPP $ msgvar (vartag <> ":" <> var)
numericOrVar _ msgvar [pdx| %_ = $var |] = msgToPP $ msgvar var
numericOrVar _ _ stmt = msgToPP . MsgUnread $ preStatementText' stmt

-- | As 'numeric', for a statement the game-text table words wherever it is
-- written with a number. Written any other way, it is written as script, which
-- also denies itself under a @NOT@.
tabledNumeric :: Monad m => StatementHandler m
tabledNumeric stmt@[pdx| %_ = !n |] = ownOrScript stmt (facts [(SlotNumber, LocNum n)]) Nothing
-- A script constant stands for its number.
tabledNumeric stmt@(Statement _ OpEq rhs) = do
    mn <- case rhs of
        GenericRhs name [] -> constantValue name
        GenericRhs tag [name] -> constantValue (tag <> ":" <> name)
        _ -> return Nothing
    case mn of
        Just n -> ownOrScript stmt (facts [(SlotNumber, LocNum n)]) Nothing
        Nothing -> preStatement stmt
tabledNumeric stmt = preStatement stmt

-- | As 'numericOrVar', for a statement the game-text table words wherever it is
-- written with a number. A number held in a variable still takes the message
-- given.
tabledNumericOrVar :: Monad m => (Text -> ScriptMessage) -> StatementHandler m
tabledNumericOrVar _ stmt@[pdx| %_ = !n |] = ownOrScript stmt (facts [(SlotNumber, LocNum n)]) Nothing
tabledNumericOrVar msgvar [pdx| %_ = $vartag:$var |] = msgToPP $ msgvar (vartag <> ":" <> var)
tabledNumericOrVar msgvar [pdx| %_ = $var |] = msgToPP $ msgvar var
tabledNumericOrVar _ stmt = msgToPP . MsgUnread $ preStatementText' stmt

-- | Handler for numeric compare statements.
numericCompare :: Monad m =>
    Text -> Text ->
    (Double -> Text -> ScriptMessage) ->
    (Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericCompare gt lt msg = compareAtom gt lt (Just msg)

-- | As 'numericCompare', for a statement the game-text table words wherever it
-- compares a number given outright. A number held in a variable still takes the
-- message given, and a number compared with @=@, which the game will not read
-- for such a statement, is written as script.
tabledCompare :: Monad m =>
    Text -> Text -> (Text -> Text -> ScriptMessage) -> StatementHandler m
tabledCompare gt lt = compareAtom gt lt Nothing

-- | Our word for a number compared with @=@, in the case of the words it
-- stands in for. The game reads an @=@ as a test for that number and no other,
-- where earlier Paradox games read it as that number or more: the wiki's
-- account of the operators says so, and of the triggers that take only @>@ or
-- @<@ it warns that @=@ "checks for the exact value". 'equalityWord' has the
-- last say on it, by where the comparison stands.
exactly :: Text -> Text
exactly like
    | Just (c, _) <- T.uncons like, isUpper c = "Exactly"
    | otherwise = "exactly"

compareAtom :: Monad m =>
    Text -> Text ->
    Maybe (Double -> Text -> ScriptMessage) ->
    (Text -> Text -> ScriptMessage)
        -> StatementHandler m
compareAtom gt _ mmsg msgvar stmt@[pdx| %_ = %num |] = case num of
    (floatRhs -> Just n) -> maybe (preStatement stmt) (\msg -> msgToPP . msg n =<< equalityWord (exactly gt)) mmsg
    GenericRhs n [] -> msgToPP . msgvar n =<< equalityWord (exactly gt)
    GenericRhs nt [nv] -> let n = nt <> nv in msgToPP . msgvar n =<< equalityWord (exactly gt)
    _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
compareAtom gt _ mmsg msgvar stmt@[pdx| %_ > %num |] = case num of
    (floatRhs -> Just n) -> compared stmt More n ((\msg -> msg n gt) <$> mmsg)
    GenericRhs n [] -> msgToPP $ msgvar n gt
    GenericRhs nt [nv] -> let n = nt <> nv in msgToPP $ msgvar n gt
    _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
compareAtom _ lt mmsg msgvar stmt@[pdx| %_ < %num |] = case num of
    (floatRhs -> Just n) -> compared stmt Less n ((\msg -> msg n lt) <$> mmsg)
    GenericRhs n [] -> msgToPP $ msgvar n lt
    GenericRhs nt [nv] -> let n = nt <> nv in msgToPP $ msgvar n lt
    _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
compareAtom _ _ _ _ stmt = preStatement stmt

-- | A number compared one way, in the game's words for comparing it that way
-- where the table has them, and otherwise in the handler's own message if it
-- has one.
compared :: Monad m =>
    GenericStatement -> Comparison -> Double -> Maybe ScriptMessage -> PPT m Lines
compared stmt comparison n = ownOrScript stmt ((facts [(SlotNumber, LocNum n)]) { fcCompare = Just comparison })

numericCompareCompound :: Monad m =>
    Text -> Text ->
    (Double -> Text -> ScriptMessage) ->
    (Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericCompareCompound gt lt msg msgvar stmt@[pdx| %_ = %rhs |] = case rhs of
    CompoundRhs [scr] -> numericCompare gt lt msg msgvar scr
    _ -> preStatement stmt
numericCompareCompound _ _ _ _ stmt = preStatement stmt

numericCompareLoc :: Monad m =>
    Text -> Text ->
    (Double -> Text -> Text -> ScriptMessage) ->
    (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericCompareLoc gt lt msg msgvar stmt@[pdx| $txt = %num |] = do
    loc <- getGameL10n txt
    eq <- equalityWord (exactly gt)
    case num of
        (floatRhs -> Just n) -> msgToPP $ msg n eq loc
        GenericRhs n [] -> msgToPP $ msgvar n eq loc
        GenericRhs nt [nv] -> let n = nt <> nv in msgToPP $ msgvar n eq loc
        _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
numericCompareLoc gt lt msg msgvar stmt@[pdx| $txt > %num |] = do
    loc <- getGameL10n txt
    case num of
        (floatRhs -> Just n) -> msgToPP $ msg n gt loc
        GenericRhs n [] -> msgToPP $ msgvar n gt loc
        GenericRhs nt [nv] -> let n = nt <> nv in msgToPP $ msgvar n gt loc
        _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
numericCompareLoc gt lt msg msgvar stmt@[pdx| $txt < %num |] = do
    loc <- getGameL10n txt
    case num of
        (floatRhs -> Just n) -> msgToPP $ msg n lt loc
        GenericRhs n [] -> msgToPP $ msgvar n lt loc
        GenericRhs nt [nv] -> let n = nt <> nv in msgToPP $ msgvar n lt loc
        _ -> warn (BadValue "numeric comparison" stmt) $ preStatement stmt
numericCompareLoc _ _ _ _ stmt = preStatement stmt

numericCompareCompoundLoc :: Monad m =>
    Text -> Text ->
    (Double -> Text -> Text -> ScriptMessage) ->
    (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericCompareCompoundLoc gt lt msg msgvar stmt@[pdx| %_ = %rhs |] = case rhs of
    -- @show_current@ only asks the game to put the amount held into the
    -- tooltip, and says nothing about what is being compared. What is left is
    -- one comparison per line, each said in turn.
    CompoundRhs scr -> case snd (extractStmt (matchLhsText "show_current") scr) of
        [] -> preStatement stmt
        comparisons -> concat <$> traverse (numericCompareLoc gt lt msg msgvar) comparisons
    _ -> preStatement stmt
numericCompareCompoundLoc _ _ _ _ stmt = preStatement stmt

-- | As 'numericCompareCompoundLoc', for a statement the game-text table words:
-- each comparison is the thing compared, by the localized name its field is
-- written with, and the number it is compared with, filling the slots @type@
-- and @amount@.
tabledCompareCompoundLoc :: Monad m =>
    Text -> Text ->
    (Double -> Text -> Text -> ScriptMessage) ->
    (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
tabledCompareCompoundLoc gt lt msg msgvar stmt@[pdx| %_ = %rhs |] = case rhs of
    CompoundRhs scr -> case snd (extractStmt (matchLhsText "show_current") scr) of
        [] -> preStatement stmt
        comparisons -> concat <$> traverse each comparisons
    _ -> preStatement stmt
    where
        each comparison@(Statement (GenericLhs txt []) _ _) = case comparedValue (SlotField "amount") comparison of
            Just (values, comparing) -> do
                loc <- getGameL10n txt
                own <- numericCompareLoc gt lt msg msgvar comparison
                tabled <- gameSentence stmt (facts ((SlotField "type", LocText loc) : values)) { fcCompare = comparing }
                return (fromMaybe own tabled)
            Nothing -> numericCompareLoc gt lt msg msgvar comparison
        each comparison = numericCompareLoc gt lt msg msgvar comparison
tabledCompareCompoundLoc _ _ _ _ stmt = preStatement stmt

-- | Handler for a statement referring to a country. Use a flag.
withFlag :: Monad m =>
    (Text -> Text -> ScriptMessage)  -> StatementHandler m
withFlag = flagAtom . Just

-- | As 'withFlag', for a statement the game-text table words in every form.
tabledFlag :: Monad m => StatementHandler m
tabledFlag = flagAtom Nothing

-- The flag fills in the country in the game's wording for the statement, where
-- it has one, with the tag behind it for whoever edits the page.
flagAtom :: Monad m =>
    Maybe (Text -> Text -> ScriptMessage) -> StatementHandler m
flagAtom mmsg stmt@[pdx| %_ = $vartag:$var |] = do
    mwhoflag <- eflag (Just HOI4Country) (Right (vartag, var))
    case mwhoflag of
        Just whoflag -> ownOrScript stmt (facts [(SlotCountry, LocWiki whoflag)]) ((\msg -> msg whoflag "") <$> mmsg)
        Nothing -> preStatement stmt
flagAtom mmsg stmt@[pdx| %_ = $who |] = do
    whoflag <- flagText (Just HOI4Country) who
    ownOrScript stmt (facts [(SlotCountry, LocWiki (whoflag <> "<!-- " <> who <> " -->"))]) ((\msg -> msg whoflag who) <$> mmsg)
flagAtom mmsg stmt@[pdx| %_ = ?who |] = do
    whoflag <- flagText (Just HOI4Country) who
    ownOrScript stmt (facts [(SlotCountry, LocWiki (whoflag <> "<!-- " <> who <> " -->"))]) ((\msg -> msg whoflag who) <$> mmsg)
flagAtom _ stmt = preStatement stmt

-- | Handler for yes-or-no statements.
withBool :: Monad m =>
    (Bool -> ScriptMessage)
        -> StatementHandler m
withBool msg stmt = do
    fullmsg <- withBool' msg stmt
    maybe (preStatement stmt)
          return
          fullmsg

-- | Handler for an effect written @= yes@ and no other way, which the game-text
-- table words. Written any other way it is written as script, and noted.
tabledAlways :: Monad m => StatementHandler m
tabledAlways stmt@[pdx| %_ = ?rhs |]
    | T.toLower rhs == "yes" = ownOrScript stmt (facts []) Nothing
tabledAlways stmt = warn (BadValue "tabledAlways" stmt) $ preStatement stmt

-- | As 'withBool', for a statement the game-text table words in every form, in
-- whatever scope it stands.
tabledBool :: Monad m => StatementHandler m
tabledBool stmt = maybe (preStatement stmt) return =<< boolAtom Nothing stmt

-- | Helper for 'withBool'.
withBool' :: Monad m =>
    (Bool -> ScriptMessage)
        -> GenericStatement
        -> PPT m (Maybe Lines)
withBool' = boolAtom . Just

-- A condition written @= no@ is said as not holding, and under a @NOT@ either is
-- said the other way about: in the game's words where it has them, and
-- otherwise by the handler's own message, which says either itself. A handler
-- with no message of its own writes the statement as script there.
boolAtom :: Monad m =>
    Maybe (Bool -> ScriptMessage) -> GenericStatement -> PPT m (Maybe Lines)
boolAtom mmsg stmt@[pdx| %_ = ?yn |] | T.map toLower yn `elem` ["yes","no","false"]
    = do negated <- getNegated
         let holds = T.toCaseFold yn == "yes"
         mgame <- gameSentence stmt ((facts []) { fcHolds = holds })
         Just <$> case (mgame, mmsg) of
             (Just game, _) -> return game
             (Nothing, Just msg) -> msgToPP (msg (holds /= negated))
             (Nothing, Nothing) -> preStatement stmt
boolAtom _ _ = return Nothing

-- | Handler for @start_resistance@, which the game-text table words: written
-- @yes@ or @no@ it starts or stops resistance outright, and written with a
-- country it starts it under that occupier.
tabledStartResistance :: Monad m => StatementHandler m
tabledStartResistance stmt@[pdx| %_ = ?yn |]
    | T.toLower yn `elem` ["yes", "no"] = ownOrScript stmt (facts [(SlotOption, LocText (T.toLower yn))]) Nothing
tabledStartResistance stmt = tabledFlag stmt

-- | Handler for statements that have a number and an icon.
numericIcon :: Monad m =>
    Text
        -> (Text -> Double -> ScriptMessage)
        -> (Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericIcon the_icon msg _ [pdx| %_ = !amt |]
    = msgToPP $ msg (iconText the_icon) amt
numericIcon the_icon _ msgvar [pdx| %_ = $amt |]
    = msgToPP $ msgvar (iconText the_icon) amt
numericIcon the_icon _ msgvar [pdx| %_ = $amttag:$amt |]
    = msgToPP $ msgvar (iconText the_icon) (amttag <> ":" <> amt)
numericIcon _ _ _ stmt = msgToPP . MsgUnread $ preStatementText' stmt

-- | Handler for statements that have a number and an icon, plus a fixed
-- localizable atom.
numericIconLoc :: Monad m =>
    Text
        -> Text
        -> (Text -> Text -> Double -> ScriptMessage)
        -> (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
numericIconLoc the_icon what msg = iconLocAtom the_icon what (Just msg)

-- | As 'numericIconLoc', for an effect the game-text table words wherever it
-- gives the amount outright. An amount held in a variable still takes the
-- message given.
tabledIconLoc :: Monad m =>
    Text -> Text -> (Text -> Text -> Text -> ScriptMessage) -> StatementHandler m
tabledIconLoc the_icon what = iconLocAtom the_icon what Nothing

iconLocAtom :: Monad m =>
    Text
        -> Text
        -> Maybe (Text -> Text -> Double -> ScriptMessage)
        -> (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
-- The amount fills in the game's wording for the effect, where it has one.
iconLocAtom the_icon what mmsg _ stmt@[pdx| %_ = !amt |]
    = do whatloc <- getGameL10n what
         ownOrScript stmt (facts [(SlotNumber, LocNum amt)]) ((\msg -> msg (iconText the_icon) whatloc amt) <$> mmsg)
iconLocAtom the_icon what _ msgvar [pdx| %_ = $amt |]
    = do whatloc <- getGameL10n what
         msgToPP $ msgvar (iconText the_icon) whatloc amt
iconLocAtom the_icon what _ msgvar [pdx| %_ = $amttag:$amt |]
    = do whatloc <- getGameL10n what
         msgToPP $ msgvar (iconText the_icon) whatloc (amttag <> ":" <> amt)
iconLocAtom _ _ _ _ stmt = msgToPP . MsgUnread $ preStatementText' stmt

-- | Handler for statements that have a number and a localizable atom.
numericLoc :: Monad m =>
    Text
        -> (Text -> Double -> ScriptMessage)
        -> StatementHandler m
numericLoc what msg [pdx| %_ = !amt |]
    = do whatloc <- getGameL10n what
         msgToPP $ msg whatloc amt
numericLoc _ _  stmt = msgToPP . MsgUnread $ preStatementText' stmt

----------------------
-- Text/value pairs --
----------------------

-- $textvalue
-- This is for statements of the form
--      head = {
--          what = some_atom
--          value = 3
--      }
-- e.g.
--      num_of_religion = {
--          religion = catholic
--          value = 0.5
--      }
-- There are several statements of this form, but with different "what" and
-- "value" labels, so the first two parameters say what those label are.
--
-- There are two message parameters, one for value < 1 and one for value >= 1.
-- In the example num_of_religion, value is interpreted as a percentage of
-- provinces if less than 1, or a number of provinces otherwise. These require
-- rather different messages.
--
-- We additionally attempt to localize the RHS of "what". If it has no
-- localization string, it gets wrapped in a @<tt>@ element instead.

data TextValue = TextValue
        {   tv_what :: Maybe Text
        ,   tv_value :: Maybe Double
        ,   tv_var :: Maybe Text
        }

newTV :: TextValue
newTV = TextValue Nothing Nothing Nothing

parseTV :: Foldable t => Text -> Text -> t GenericStatement -> TextValue
parseTV whatlabel vallabel = foldl' addLine newTV
    where
        addLine :: TextValue -> GenericStatement -> TextValue
        addLine tv [pdx| $label = ?what |] | sameKey label whatlabel
            = tv { tv_what = Just what }
        addLine tv [pdx| $label = !val |] | sameKey label vallabel
            = tv { tv_value = Just val }
        addLine tv [pdx| $label = $vartag:$val |] | sameKey label vallabel
            = tv { tv_var = Just (vartag <> ":" <> val) }
        addLine tv [pdx| $label = $val |] | sameKey label vallabel
            = tv { tv_var = Just val }
        addLine nor stmt = warn (UnknownSection ("parseTV " <> whatlabel) stmt) nor

data TextValueComp = TextValueComp
        {   tvc_what :: Maybe Text
        ,   tvc_value :: Maybe Double
        ,   tvc_var :: Maybe Text
        ,   tvc_comp :: Maybe Text
        ,   tvc_compare :: Maybe Comparison
            -- ^ Which way a number given outright is compared; 'Nothing' for @=@.
        }

newTVC :: TextValueComp
newTVC = TextValueComp Nothing Nothing Nothing Nothing Nothing

parseTVC :: Foldable t =>
    Text -> Text -> Text -> Text -> t GenericStatement -> TextValueComp
parseTVC whatlabel vallabel gt lt = foldl' addLine newTVC
    where
        addLine :: TextValueComp -> GenericStatement -> TextValueComp
        addLine tvc [pdx| $label = ?what |] | sameKey label whatlabel
            = tvc { tvc_what = Just what }
        addLine tvc [pdx| $label = !val |] | sameKey label vallabel
            = tvc { tvc_value = Just val, tvc_comp = Just (exactly gt), tvc_compare = Nothing }
        addLine tvc [pdx| $label > !val |] | sameKey label vallabel
            = tvc { tvc_value = Just val, tvc_comp = Just gt, tvc_compare = Just More }
        addLine tvc [pdx| $label < !val |] | sameKey label vallabel
            = tvc { tvc_value = Just val, tvc_comp = Just lt, tvc_compare = Just Less }
        addLine tvc [pdx| $label = $vartag:$val |] | sameKey label vallabel
            = tvc { tvc_var = Just (vartag <> ":" <> val), tvc_comp = Just (exactly gt) }
        addLine tvc [pdx| $label > $vartag:$val |] | sameKey label vallabel
            = tvc { tvc_var = Just (vartag <> ":" <> val), tvc_comp = Just gt }
        addLine tvc [pdx| $label < $vartag:$val |] | sameKey label vallabel
            = tvc { tvc_var = Just (vartag <> ":" <> val), tvc_comp = Just lt }
        addLine tvc [pdx| $label = $val |] | label == vallabel
            = tvc { tvc_var = Just val, tvc_comp = Just (exactly gt) }
        addLine tvc [pdx| $label > $val |] | label == vallabel
            = tvc { tvc_var = Just val, tvc_comp = Just gt }
        addLine tvc [pdx| $label < $val |] | label == vallabel
            = tvc { tvc_var = Just val, tvc_comp = Just lt  }
        addLine nor stmt = warn (UnknownSection ("parseTVC " <> whatlabel) stmt) nor

textValue :: forall m. Monad m =>
    Text                                             -- ^ Label for "what"
        -> Text                                      -- ^ Label for "how much"
        -> (Text -> Text -> Double -> ScriptMessage) -- ^ Message constructor, if abs value < 1
        -> (Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor, if abs value >= 1
        -> (Text -> PPT m (Text, Text)) -- ^ Action to localize and get icon (applied to RHS of "what")
        -> StatementHandler m
textValue whatlabel vallabel valmsg varmsg loc stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_tv (parseTV whatlabel vallabel scr)
    where
        pp_tv :: TextValue -> PPT m ScriptMessage
        pp_tv tv = case (tv_what tv, tv_value tv, tv_var tv) of
            (Just what, Just value, _) -> do
                (what_icon, what_loc) <- loc what
                return $ valmsg what_icon what_loc value
            (Just what, _, Just var) -> do
                (what_icon, what_loc) <- loc what
                return $ varmsg what_icon what_loc var
            _ -> return $ preMessage stmt
textValue _ _ _ _ _ stmt = preStatement stmt

textValueCompare :: forall m. Monad m =>
    Text                                             -- ^ Label for "what"
        -> Text                                      -- ^ Label for "how much"
        -> Text
        -> Text
        -> (Text -> Text -> Text -> Double -> ScriptMessage) -- ^ Message constructor, for val
        -> (Text -> Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor, for var
        -> (Text -> PPT m (Text, Text)) -- ^ Action to localize and get icon (applied to RHS of "what")
        -> StatementHandler m
textValueCompare whatlabel vallabel gt lt valmsg varmsg loc stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_tv (parseTVC whatlabel vallabel gt lt scr)
    where
        pp_tv :: TextValueComp -> PPT m ScriptMessage
        pp_tv tvc = case (tvc_what tvc, tvc_value tvc, tvc_var tvc, tvc_comp tvc) of
            (Just what, Just value, _, Just written) -> do
                (what_icon, what_loc) <- loc what
                comp <- equalityWord written
                return $ valmsg what_icon what_loc comp value
            (Just what, _, Just var, Just written) -> do
                (what_icon, what_loc) <- loc what
                comp <- equalityWord written
                return $ varmsg what_icon what_loc comp var
            _ -> return $ preMessage stmt
textValueCompare _ _ _ _ _ _ _ stmt = preStatement stmt

-- | As 'textValueCompare', for a statement the game-text table words wherever it
-- compares a number given outright. The thing compared goes into the game's
-- words as the slot given, written the way the action given writes it. A
-- number held in a variable still takes the message given, and a number
-- compared with @=@, which the game will not read for such a statement, is
-- written as script.
tabledTextValueCompare :: forall m. Monad m =>
    Text                                             -- ^ Label for "what"
        -> Text                                      -- ^ Label for "how much"
        -> Text
        -> Text
        -> (Text -> Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor, for var
        -> (Text -> PPT m (Text, Text)) -- ^ Action to localize and get icon, for var
        -> Slot                           -- ^ Where the thing compared goes in the game's words
        -> (Text -> PPT m Text)         -- ^ How the wiki writes the thing compared
        -> StatementHandler m
tabledTextValueCompare whatlabel vallabel gt lt varmsg loc slot wiki stmt@[pdx| %_ = @scr |] =
    case parseTVC whatlabel vallabel gt lt scr of
        TextValueComp { tvc_what = Just what, tvc_value = Just value, tvc_compare = Just comparison } -> do
            shown <- wiki what
            let fc = facts [(slot, LocWiki shown), (SlotNumber, LocNum value)]
            ownOrScript stmt fc { fcCompare = Just comparison } Nothing
        TextValueComp { tvc_what = Just what, tvc_var = Just var, tvc_comp = Just comp } -> do
            (what_icon, what_loc) <- loc what
            msgToPP $ varmsg what_icon what_loc comp var
        _ -> preStatement stmt
tabledTextValueCompare _ _ _ _ _ _ _ _ stmt = preStatement stmt

withNonlocTextValue :: forall m. Monad m =>
    Text                                             -- ^ Label for "what"
        -> Text                                      -- ^ Label for "how much"
        -> ScriptMessage                             -- ^ submessage to send
        -> (Text -> Text -> Double -> Text -> ScriptMessage) -- ^ Message constructor
        -> (Text -> Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor
        -> StatementHandler m
withNonlocTextValue whatlabel vallabel submsg valmsg varmsg stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_tv (parseTV whatlabel vallabel scr)
    where
        pp_tv :: TextValue -> PPT m ScriptMessage
        pp_tv tv = case (tv_what tv, tv_value tv, tv_var tv) of
            (Just what, Just value, _) -> do
                mloc <- getGameL10nIfPresent what
                let loc = fromMaybe "" mloc
                extratext <- messageText submsg
                return $ valmsg extratext what value loc
            (Just what, _, Just var) -> do
                mloc <- getGameL10nIfPresent what
                let loc = fromMaybe "" mloc
                extratext <- messageText submsg
                return $ varmsg extratext what var loc
            _ -> return $ preMessage stmt
withNonlocTextValue _ _ _ _ _ stmt = preStatement stmt

data ValueValue = ValueValue
        {   vv_what :: Maybe Double
        ,   vv_value :: Maybe Double
        ,   vv_var :: Maybe Text
        }

newVV :: ValueValue
newVV = ValueValue Nothing Nothing Nothing

parseVV :: Foldable t => Text -> Text -> t GenericStatement -> ValueValue
parseVV whatlabel vallabel = foldl' addLine newVV
    where
        addLine :: ValueValue -> GenericStatement -> ValueValue
        addLine vv [pdx| $label = !what |] | label == whatlabel
            = vv { vv_what = Just what }
        addLine vv [pdx| $label = !val |] | label == vallabel
            = vv { vv_value = Just val }
        addLine vv [pdx| $label = !val |] | label == vallabel
            = vv { vv_value = Just val }
        addLine nor stmt = warn (UnknownSection ("parseVV " <> whatlabel) stmt) nor

valueValue :: forall m. Monad m =>
    Text                                             -- ^ Label for "what"
        -> Text                                      -- ^ Label for "how much"
        -> (Double -> Double -> ScriptMessage) -- ^ Message constructor, if abs value < 1
        -> (Double -> Text -> ScriptMessage) -- ^ Message constructor, if abs value >= 1
        -> StatementHandler m
valueValue whatlabel vallabel valmsg varmsg stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_vv (parseVV whatlabel vallabel scr)
    where
        pp_vv :: ValueValue -> PPT m ScriptMessage
        pp_vv vv = case (vv_what vv, vv_value vv, vv_var vv) of
            (Just what, Just value, _) ->
                return $ valmsg what value
            (Just what, _, Just var) ->
                return $ varmsg what var
            _ -> return $ preMessage stmt
valueValue _ _ _ _ stmt = preStatement stmt

-- | Handler for statements whose right-hand side is a province id, shown with
-- its victory point name where it has one.
withProvince :: forall m. Monad m =>
    (Text -> ScriptMessage) -> StatementHandler m
withProvince msg [pdx| %_ = !provid |]
    = msgToPP . msg =<< getProvinceLoc provid
withProvince _ stmt = preStatement stmt

-- | Statements of the form
-- @
--      has_trade_modifier = {
--          who = ROOT
--          name = merchant_recalled
--      }
-- @
data TextAtom = TextAtom
        {   ta_what :: Maybe Text
        ,   ta_atom :: Maybe Text
        }

newTA :: TextAtom
newTA = TextAtom Nothing Nothing

parseTA :: Foldable t => Text -> Text -> t GenericStatement -> TextAtom
parseTA whatlabel atomlabel scr = foldl' addLine newTA scr
    where
        addLine :: TextAtom -> GenericStatement -> TextAtom
        addLine ta [pdx| $label = ?what |]
            | sameKey label whatlabel
            = ta { ta_what = Just what }
        addLine ta [pdx| $label = ?at |]
            | sameKey label atomlabel
            = ta { ta_atom = Just at }
        addLine ta scr = warn (UnknownSection "parseTA" scr) ta

textAtom :: forall m. Monad m =>
    Text -- ^ Label for "what" (e.g. "who")
        -> Text -- ^ Label for atom (e.g. "name")
        -> (Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor
        -> (Text -> PPT m (Maybe Text)) -- ^ Action to localize, get icon, etc. (applied to RHS of "what")
        -> StatementHandler m
textAtom whatlabel atomlabel msg loc stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_ta (parseTA whatlabel atomlabel scr)
    where
        pp_ta :: TextAtom -> PPT m ScriptMessage
        pp_ta ta = case (ta_what ta, ta_atom ta) of
            (Just what, Just atom) -> do
                mwhat_loc <- loc what
                atom_loc <- getGameL10n atom
                let what_icon = iconText what
                    what_loc = fromMaybe (typewriterText what) mwhat_loc
                return $ msg what_icon what_loc atom_loc
            _ -> return $ preMessage stmt
textAtom _ _ _ _ stmt = preStatement stmt

-- | As 'textAtom', for a statement the game-text table words in every form.
-- What it names and what it sets that to each go in under their localized
-- name, or as script writes them where the localization has none.
tabledTextAtom :: forall m. Monad m =>
    Text -- ^ Label for "what" (e.g. "rule")
        -> Text -- ^ Label for atom (e.g. "option")
        -> (Text -> PPT m (Maybe Text)) -- ^ Action to localize the RHS of "what"
        -> StatementHandler m
tabledTextAtom whatlabel atomlabel loc stmt@[pdx| %_ = @scr |] =
    case parseTA whatlabel atomlabel scr of
        TextAtom (Just what) (Just atom) -> do
            mwhat_loc <- loc what
            atom_loc <- getGameL10n atom
            -- A name the game draws a flag in front of, written @\@TAG Name@,
            -- is that country as the wiki writes one.
            what_shown <- case T.words <$> (T.stripPrefix "@" =<< mwhat_loc) of
                Just (tag : _ : _) | T.length tag == 3 -> LocWiki <$> flagText (Just HOI4Country) tag
                _ -> return (maybe (LocWiki (typewriterText what)) LocText mwhat_loc)
            ownOrScript stmt (facts
                [ (SlotName, what_shown)
                , (SlotOption, if atom_loc == atom then LocWiki (typewriterText atom) else LocText atom_loc)
                ]) Nothing
        _ -> preStatement stmt
tabledTextAtom _ _ _ stmt = preStatement stmt

textAtomKey :: forall m. Monad m =>
    Text -- ^ Label for "what" (e.g. "who")
        -> Text -- ^ Label for atom (e.g. "name")
        -> (Text -> Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor
        -> (Text -> PPT m (Maybe Text)) -- ^ Action to localize, get icon, etc. (applied to RHS of "what")
        -> StatementHandler m
textAtomKey whatlabel atomlabel msg loc stmt@[pdx| %_ = @scr |]
    = msgToPP =<< pp_ta (parseTA whatlabel atomlabel scr)
    where
        pp_ta :: TextAtom -> PPT m ScriptMessage
        pp_ta ta = case (ta_what ta, ta_atom ta) of
            (Just what, Just atom) -> do
                mwhat_loc <- loc what
                -- Where the atom is a decision, its name is a link to it.
                atom_loc <- decisionLink atom =<< getGameL10n atom
                let what_loc = fromMaybe (typewriterText what) mwhat_loc
                return $ msg what_loc atom_loc what atom
            _ -> return $ preMessage stmt
textAtomKey _ _ _ _ stmt = preStatement stmt

-- | Helper for effects, where the argument is a single statement in a clause
-- E.g. generate_traitor_advisor_effect

getEffectArg :: Text -> GenericStatement -> Maybe GenericRhs
getEffectArg tArg stmt@[pdx| %_ = @scr |] = case scr of
        [[pdx| $arg = %val |]] | T.toLower arg == tArg -> Just val
        _ -> Nothing
getEffectArg _ _ = Nothing

simpleEffectNum :: forall m. Monad m => Text ->  (Double -> ScriptMessage) -> StatementHandler m
simpleEffectNum tArg msg stmt =
    case getEffectArg tArg stmt of
        Just (FloatRhs num) -> msgToPP (msg num)
        Just (IntRhs num) -> msgToPP (msg (fromIntegral num))
        _ -> warn (UnknownSection "simpleEffectNum" stmt) $ preStatement stmt

simpleEffectAtom :: forall m. Monad m => Text -> (Text -> Text -> ScriptMessage) -> StatementHandler m
simpleEffectAtom tArg msg stmt =
    case getEffectArg tArg stmt of
        Just (GenericRhs atom _) -> do
            loc <- getGameL10n atom
            msgToPP $ msg (iconText atom) loc
        _ -> warn (UnknownSection "simpleEffectAtom" stmt) $ preStatement stmt

------------------------------------------
-- handlers for various flag statements --
------------------------------------------
withMaybelocAtom2 :: Monad m =>
    ScriptMessage
        -> (Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
withMaybelocAtom2 submsg msg [pdx| %_ = ?txt |] = do
    mloc <- getGameL10nIfPresent txt
    let loc = fromMaybe "" mloc
    extratext <- messageText submsg
    msgToPP $ msg extratext txt loc
withMaybelocAtom2 _ _ stmt = preStatement stmt

------ region handler -----

withRegion :: Monad m =>
        StatementHandler m
withRegion stmt@[pdx| %lhs = $vartag:$var |] = do
    mtagloc <- tagged vartag var
    case mtagloc of
        Just tagloc -> msgToPP $ MsgRegion tagloc
        Nothing -> preStatement stmt
withRegion stmt@[pdx| %lhs = $var |]
    = msgToPP $ MsgRegion (typewriterText var)
withRegion [pdx| %lhs = !stateid |]
    = msgToPP . MsgRegion =<< getRegionLoc stateid
withRegion stmt = preStatement stmt
