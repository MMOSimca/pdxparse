{-|
Module      : HOI4.Handlers.Ideas
Description : Ideas

Handlers for adding, removing, swapping and timing ideas, and for writing
out what an idea is.
-}
module HOI4.Handlers.Ideas (
        amountTakenIdeas
    ,   handleSwapIdeas
    ,   handleTimedIdeas
    ,   handleIdeas
    ,   tabledIdeas
    ,   showIdea
    ,   shownIdea
    ) where

import qualified Data.HashMap.Strict as HM
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import Control.Applicative ((<|>))

import Abstract -- everything
import qualified Doc -- everything
import MessageTools (formatDays, formatMonths, typewriterText)
import ParseWarnings (ParseWarning (..), warn)
import QQ -- everything
import StatementUtils (matchLhsText)
import SettingsTypes (concatMapM, LocArg (..))
import HOI4.GameL10n (getGameInterfaceNamed, getGameInterfaceIfPresent)

import {-# SOURCE #-} HOI4.Common (ppOne)
import HOI4.GameTextTable (Slot (..))
import HOI4.Localization
import HOI4.Messages -- everything
import HOI4.Types -- everything

import HOI4.Handlers.Core (getbaretraits, joinClauses, plainLine, preStatement, thisContext)
import HOI4.Handlers.GameText (Comparison (..), Facts (..), facts, ownLines, ownOr, ownOrScript)
import HOI4.Handlers.Generic (parseTA, TextAtom (..))
import HOI4.Handlers.Industry (mioTooltip)
import HOI4.Handlers.Characters (getLeaderTraits)
import HOI4.Handlers.Modifiers (handleModifier, handleResearchBonus, handleTargetedModifier)

-- | Handler for @amount_taken_ideas@, which counts how many of a country's idea
-- slots of a kind are filled. An advisor, a theorist and the rest are all ideas
-- as far as script is concerned, so this is how it asks how many of them a
-- country has taken on.
amountTakenIdeas :: forall m. Monad m => StatementHandler m
amountTakenIdeas stmt@[pdx| %_ = @scr |] = case foldl' addLine (Nothing, []) scr of
    (Just (comp, amt), slots@(_:_)) -> do
        slotlocs <- traverse getGameL10n slots
        ownOrScript stmt (facts [(SlotNumber, LocNum amt), (SlotName, LocText (joinClauses slotlocs))])
            { fcCompare = Just comp } Nothing
    _ -> preStatement stmt
    where
        addLine (amt, slots) [pdx| amount > !n |] = (Just (More, n), slots)
        addLine (amt, slots) [pdx| amount < !n |] = (Just (Less, n), slots)
        addLine (amt, slots) [pdx| amount = !n |] = (Just (Exactly, n), slots)
        -- The slots are named one after another with nothing between them, or
        -- written out bare where there is only the one to name.
        addLine (amt, slots) [pdx| slots = @scr |] = (amt, slots ++ mapMaybe slotName scr)
        addLine (amt, slots) [pdx| slots = $slot |] = (amt, slots ++ [slot])
        addLine acc stmt = warn (UnknownSection "amount_taken_ideas" stmt) acc
        slotName (StatementBare (GenericLhs slot [])) = Just slot
        slotName _ = Nothing
amountTakenIdeas stmt = preStatement stmt

-----------------
-- handle idea --
-----------------

handleSwapIdeas :: forall m. Monad m =>
        StatementHandler m
handleSwapIdeas stmt@[pdx| %_ = @scr |]
    = pp_si (parseTA "add_idea" "remove_idea" ideaFields)
    where
        -- How long the new idea is held for, which is no idea to swap.
        (durations, ideaFields) = span' isDuration scr
        span' p xs = (filter p xs, filter (not . p) xs)
        isDuration s = matchLhsText "days" s || matchLhsText "add_days" s
        durationValues = concat
            [ case s of
                [pdx| days = !n |] | n <= (0 :: Double) -> [(SlotField "clear_days", LocText "")]
                                   | otherwise -> [(SlotField "days", LocNum n)]
                [pdx| add_days = !n |] -> [(SlotField "add_days", LocNum (n :: Double))]
                _ -> []
            | s <- durations ]
        pp_si :: TextAtom -> PPT m Lines
        pp_si ta = case (ta_what ta, ta_atom ta) of
            (Just what, Just atom) -> do
                add_loc <- handleIdeaWithEffects True what
                remove_loc <- handleIdea False atom
                case (add_loc, remove_loc) of
                    (Just (addcategory, addideaIcon, addideaKey, addidea_loc, maddeffectbox),
                     Just (category, ideaIcon, ideaKey, idea_loc, _)) -> do
                        let same = addidea_loc == idea_loc
                            values = [ (SlotField "remove_idea", LocWiki (namedIdea ideaIcon ideaKey idea_loc))
                                     , (SlotField "add_idea", LocWiki (namedIdea addideaIcon addideaKey addidea_loc)) ]
                                ++ [ (SlotField "same", LocText "") | same ]
                                ++ durationValues
                            msg | same = MsgModifyIdea category ideaIcon ideaKey idea_loc
                                            addcategory addideaIcon addideaKey addidea_loc
                                | otherwise = MsgReplaceIdea category ideaIcon ideaKey idea_loc
                                            addcategory addideaIcon addideaKey addidea_loc
                        idmsg <- ownOr stmt (facts values) msg
                        return $ idmsg ++ fromMaybe [] maddeffectbox
                    _ -> preStatement stmt
            _ -> preStatement stmt
handleSwapIdeas stmt = preStatement stmt

-- | The unit a timed idea's run is counted in. Script gives it in any of the
-- three, and each is written out in the unit it was given in rather than turned
-- into another: a run of months is a run of months to the reader as much as to
-- the game.
data TimedIdeaUnit = InDays | InMonths | InYears

unitName :: TimedIdeaUnit -> Text
unitName InDays = "days"
unitName InMonths = "months"
unitName InYears = "years"

-- | What script says of a timed idea: which idea it is, how long it is held
-- for, and the unit that length is counted in. The length is either given
-- outright or held in a variable, which is named where the number would stand.
data TimedIdea = TimedIdea
    {   ti_idea :: Maybe Text
    ,   ti_length :: Maybe Double
    ,   ti_lengthvar :: Maybe Text
    ,   ti_unit :: TimedIdeaUnit
    }

newTI :: TimedIdea
newTI = TimedIdea Nothing Nothing Nothing InDays

-- | Handler for @add_timed_idea@ and @modify_timed_idea@, which the game-text
-- table words: the idea, and the time it is held for or the time it is held
-- for longer or shorter, in the unit script gives it in.
handleTimedIdeas :: forall m. Monad m =>
        (Text -> Text -> Text -> Text -> Double -> ScriptMessage) -- ^ Message constructor for a run of days
        -> (Text -> Text -> Text -> Text -> Double -> ScriptMessage) -- ^ Message constructor for a run of months
        -> (Text -> Text -> Text -> Text -> Text -> Text -> ScriptMessage) -- ^ Message constructor for a run held in a variable, told the unit it is counted in
        -> StatementHandler m
handleTimedIdeas msgdays msgmonths msgvar stmt@[pdx| %_ = @scr |]
    = case (ti_idea ti, mrun) of
        (Just what, Just msg) -> do
            mfound <- handleIdea True what
            case mfound of
                Nothing -> preStatement stmt
                Just (category, shown, key, loc, meffectbox) -> do
                    line <- ownOr stmt (facts (values shown key loc)) (msg category shown key loc)
                    return (line ++ fromMaybe [] meffectbox)
        _ -> preStatement stmt
    where
        ti = foldl' addLine newTI scr
        addLine :: TimedIdea -> GenericStatement -> TimedIdea
        addLine t [pdx| idea = ?txt |] = t { ti_idea = Just txt }
        addLine t [pdx| days = !n |] = t { ti_length = Just n, ti_unit = InDays }
        addLine t [pdx| months = !n |] = t { ti_length = Just n, ti_unit = InMonths }
        addLine t [pdx| years = !n |] = t { ti_length = Just n, ti_unit = InYears }
        addLine t [pdx| days = ?txt |] = t { ti_lengthvar = Just txt, ti_unit = InDays }
        addLine t [pdx| months = ?txt |] = t { ti_lengthvar = Just txt, ti_unit = InMonths }
        addLine t [pdx| years = ?txt |] = t { ti_lengthvar = Just txt, ti_unit = InYears }
        addLine t stmt = warn (UnknownSection "timed idea" stmt) t
        -- A year is twelve months, which is the one turn between units that
        -- loses nothing. A run held in a variable is left in the unit it was
        -- given in, there being no number to turn.
        mrun = case (ti_length ti, ti_lengthvar ti) of
            (Just n, _) -> Just $ case ti_unit ti of
                InDays -> \c i k l -> msgdays c i k l n
                InMonths -> \c i k l -> msgmonths c i k l n
                InYears -> \c i k l -> msgmonths c i k l (n * 12)
            (_, Just var) -> Just (\c i k l -> msgvar c i k l var (unitName (ti_unit ti)))
            _ -> Nothing
        -- The time, without its sign: one taken off is said in words of its
        -- own.
        timeDesc = case (ti_length ti, ti_lengthvar ti) of
            (Just n, _) -> Just $ LocText $ case ti_unit ti of
                InDays -> formatDays (abs n)
                InMonths -> formatMonths (abs n)
                InYears -> formatMonths (abs n * 12)
            (_, Just var) -> Just (LocWiki (typewriterText var <> " " <> unitName (ti_unit ti)))
            _ -> Nothing
        values shown key loc = [ (SlotField "idea", LocWiki (namedIdea shown key loc)) ]
            ++ [ (SlotField "time", t) | Just t <- [timeDesc] ]
            ++ [ (SlotField "shortened", LocText "") | Just n <- [ti_length ti], n < 0 ]
handleTimedIdeas _ _ _ stmt = preStatement stmt

handleIdeas :: forall m. Monad m =>
    Bool ->
    (Text -> Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
handleIdeas addIdea = ideasAtom addIdea . Just

-- | As 'handleIdeas' for @has_idea@, which the game-text table words for the one
-- idea it names. Script does not write it over several ideas at once, and where
-- it does, the statement is written as script.
tabledIdeas :: Monad m => StatementHandler m
tabledIdeas = ideasAtom False Nothing

ideasAtom :: forall m. Monad m =>
    Bool ->
    Maybe (Text -> Text -> Text -> Text -> ScriptMessage)
        -> StatementHandler m
ideasAtom addIdea mmsg stmt@[pdx| $lhs = %idea |] = case idea of
    CompoundRhs ideas
        | length ideas == 1 -> ideaLine (mconcat $ map getbareidea ideas)
        | Just msg <- mmsg -> ownLines (facts []) $ do
            ideashandle <- mapM (handleIdea addIdea . getbareidea) ideas
            let ideashandled = catMaybes ideashandle
                ideasmsgd :: [(Text, Text, Text, Text, Maybe Lines)] -> PPT m [Lines]
                ideasmsgd ihs = mapM (\ih ->
                        let (category, ideaIcon, ideaKey, idea_loc, effectbox) = ih in
                        return (Line (msg category ideaIcon ideaKey idea_loc) [] : fromMaybe [] effectbox)
                            ) ihs
            ideasmsgdd <- ideasmsgd ideashandled
            return $ mconcat ideasmsgdd
        | otherwise -> preStatement stmt
    GenericRhs txt [] -> ideaLine txt
    _ -> preStatement stmt
    where
        -- The game words an idea by the category it is filed under, and the
        -- wiki names it by its picture and name.
        ideaLine :: Text -> PPT m Lines
        ideaLine name = do
            mslot <- ideaSlot name
            mfound <- if isJust mmsg then handleIdea addIdea name else askedIdea name
            case mfound of
                Nothing -> preStatement stmt
                Just (category, shown, key, loc, meffectbox) -> do
                    line <- ownOrScript stmt
                                ((facts [(SlotIdea, LocWiki (namedIdea shown key loc))]) { fcIdeaSlot = mslot })
                                ((\msg -> msg category shown key loc) <$> mmsg)
                    return (line ++ fromMaybe [] meffectbox)
ideasAtom _ _ stmt = preStatement stmt

getbareidea :: GenericStatement -> Text
getbareidea (StatementBare (GenericLhs e [])) = e
-- Script also names the idea in a field of its own rather than writing it bare.
getbareidea [pdx| idea = $e |] = e
getbareidea _ = "<!-- Check Script -->"

handleIdea :: Monad m =>
        Bool -> Text ->
           PPT m (Maybe (Text, Text, Text, Text, Maybe Lines))
handleIdea = handleIdea' False True

-- | As 'handleIdea', for a condition asking after an idea rather than an
-- effect handing one out or taking one away.
askedIdea :: Monad m =>
        Text -> PPT m (Maybe (Text, Text, Text, Text, Maybe Lines))
askedIdea = handleIdea' False False False

-- | As 'handleIdea', for an idea named for what it grants rather than to say
-- which one it is. A national spirit says what it grants wherever it turns up,
-- while a designer or a company is usually only named -- but where one is
-- swapped for an improved version, what the new one grants is the whole of what
-- the swap does, so it is written out whatever kind of idea it is.
handleIdeaWithEffects :: Monad m =>
        Bool -> Text ->
           PPT m (Maybe (Text, Text, Text, Text, Maybe Lines))
handleIdeaWithEffects = handleIdea' True True

-- | The category an idea is filed under, or the slot an advisor's idea fills,
-- as script names them, which is what the game picks its words for the idea
-- by. The idea is found the way 'handleIdea' finds it.
ideaSlot :: Monad m => Text -> PPT m (Maybe Text)
ideaSlot ide = do
    ides <- getIdeas
    charto <- getCharToken
    return $ (id_category <$> lookupAnyCase ide ides)
         <|> (adv_advisor_slot <$> lookupAnyCase ide charto)

-- | Look an idea up by its name. Script writes an idea's name in whatever case
-- it likes and the game finds it either way, so a miss is looked for again
-- without regard for case.
lookupAnyCase :: Text -> HM.HashMap Text v -> Maybe v
lookupAnyCase name table = HM.lookup name table <|>
    listToMaybe [v | (k, v) <- HM.toList table, T.toLower k == T.toLower name]

handleIdea' :: Monad m =>
        Bool -> Bool -> Bool -> Text ->
           PPT m (Maybe (Text, Text, Text, Text, Maybe Lines))
handleIdea' always effect addIdea ide = do
    ides <- getIdeas
    charto <- getCharToken
    let midea = lookupAnyCase ide ides
    case midea of
        Just iidea -> do
            let ideaKey = id_id iidea
                ideaname = id_name iidea
                -- An idea filed under @hidden_ideas@ is one no screen of the
                -- game lists: script's way of having a country carry
                -- modifiers out of sight.
                hidden = id_category iidea == "hidden_ideas"
            -- Such an idea is seldom given a picture, there being nowhere
            -- for the game to draw it, and one the game does not have is not
            -- asked for.
            ideaIcon <- if hidden then fromMaybe "" <$> getIdeaIconIfPresent iidea
                                  else getIdeaIcon iidea
            -- The idea's name and what it grants are drawn for the country
            -- gaining it, which is the current scope, whose own ROOT it is.
            idea_loc <- thisContext $ getGameL10n ideaname
            category <- if id_category iidea == "country" then getGameL10n "FE_COUNTRY_SPIRIT"
                -- The game has no name for the category either.
                else if hidden then return "hidden national spirit"
                else getGameL10n $ id_category iidea
            -- What an idea grants is never a condition, whatever the statement
            -- naming the idea stands under.
            effectbox <- withNegated False $ thisContext $ modmessage iidea idea_loc ideaKey ideaIcon
            -- A hidden idea's name is often that of something else the
            -- country has, or no name at all, so what it grants is the one
            -- thing that says which it is -- as much where it is taken away
            -- as where it is handed out.
            effectboxNS <- if (addIdea && (always || id_category iidea == "country")) || (effect && hidden)
                              then return $ Just effectbox else return Nothing
            -- The wiki has an icon of its own for each of the country's laws,
            -- keyed by the law's name, and shows a law by that rather than by
            -- the picture the game draws it with. Every other idea has no such
            -- icon and is shown by its picture.
            let shown | id_law iidea = iconText idea_loc
                      | T.null ideaIcon = ""
                      | otherwise = "[[File:" <> ideaIcon <> ".png|28px]]"
            return $ Just (category, shown, ideaKey, idea_loc, effectboxNS)
        Nothing -> case lookupAnyCase ide charto of
            -- Not an idea of the files we read: a name built at run time out of
            -- variables, or one a mod adds. What the script calls it is what
            -- there is to name it by, and saying that much beats saying nothing.
            Nothing -> do
                category <- getGameL10n "FE_COUNTRY_SPIRIT"
                mloc <- getGameL10nIfPresent ide
                return $ Just (category, "", ide, fromMaybe (typewriterText ide) mloc, Nothing)
            Just cchat -> do
                let namekey = adv_cha_id cchat
                mloc <- getGameL10nIfPresent $ adv_cha_name cchat
                name_loc <- case mloc of
                    Just nloc -> return nloc
                    _ -> getGameL10n $ adv_idea_token cchat
                slot <- getGameL10n (adv_advisor_slot cchat)
                return $ Just (slot, "", namekey, name_loc, Nothing)

-- | The picture the game shows an idea with, where it has one.
getIdeaIconIfPresent :: Monad m => HOI4Idea -> PPT m (Maybe Text)
getIdeaIconIfPresent iidea = do
    micon <- getGameInterfaceIfPresent ("GFX_idea_" <> id_id iidea)
    case micon of
        Nothing -> getGameInterfaceIfPresent (id_picture iidea)
        Just idicon -> return (Just idicon)

-- | The picture the game shows an idea with, falling back on the generic one.
getIdeaIcon :: Monad m => HOI4Idea -> PPT m Text
getIdeaIcon iidea = do
    micon <- getGameInterfaceIfPresent ("GFX_idea_" <> id_id iidea)
    case micon of
        Nothing -> getGameInterfaceNamed (id_picture iidea)
        Just idicon -> return idicon

-- | What an idea named by a @show_ideas_tooltip@ grants. An idea in the idea
-- files gets the same effect box as one that is handed out for good; an advisor
-- has no such box, since their entry holds little beyond their name and the
-- trait that comes with the post.
showIdea :: Monad m => StatementHandler m
showIdea stmt = either id id <$> shownIdea stmt

-- | As 'showIdea', saying which way the idea is shown: on the left as an effect
-- box, which is a block in its own right, and on the right as lines of a list.
-- Under a heading announcing the idea's slot the two do not stand alike.
shownIdea :: Monad m =>
    GenericStatement -> PPT m (Either Lines Lines)
shownIdea stmt@[pdx| %_ = $idea |] = do
    ides <- getIdeas
    charto <- getCharToken
    case HM.lookup idea ides of
        Just iidea -> do
            -- Drawn for the country whose idea it is: see 'handleIdea''.
            idea_loc <- thisContext $ getGameL10n (id_name iidea)
            ideaIcon <- getIdeaIcon iidea
            Left <$> thisContext (modmessage iidea idea_loc (id_id iidea) ideaIcon)
        Nothing -> case HM.lookup idea charto of
            Just ccharto -> Right <$> showAdvisor idea ccharto
            -- Script also points this at things that are not ideas at all, a
            -- military industrial organization most often. There is nothing to
            -- list for those, but they are localized, so they can at least be
            -- named rather than left as script.
            Nothing -> Right <$> mioTooltip MsgShowMio stmt
shownIdea stmt = Left <$> preStatement stmt

-- | Name an advisor, with the trait their post comes with, and list everything
-- the post grants under them. Which of the modifiers the trait rather than the
-- advisor's own entry supplies is of no interest on the wiki, so they are shown
-- as one list.
showAdvisor :: Monad m => Text -> HOI4Advisor -> PPT m Lines
showAdvisor token adv = do
    let traits = fromMaybe [] (adv_traits adv)
    mloc <- getGameL10nIfPresent (adv_cha_name adv)
    name_loc <- maybe (getGameL10n (adv_idea_token adv)) return mloc
    -- Some trait names are laid out over two lines ("Armor\n(Expert)"), which
    -- would end the list item they are written into.
    traitlocs <- traverse (fmap Doc.oneLine . getGameL10n) traits
    traitmsg <- concatMapM getLeaderTraits traits
    modmsg <- maybe (return []) handleModifier (adv_modifier adv)
    resmsg <- maybe (return []) handleResearchBonus (adv_research_bonus adv)
    return [Line (MsgShowAdvisor name_loc token (T.intercalate ", " traitlocs))
                (traitmsg ++ modmsg ++ resmsg)]

modmessage :: forall m. Monad m => HOI4Idea -> Text -> Text -> Text -> PPT m Lines
modmessage iidea idea_loc ideaKey ideaIcon = do
        do
            ideaDesc <- case id_desc_loc iidea of
                Just desc -> return $ Doc.nl2br desc
                _ -> return ""
            -- A company's or an advisor's trait names the kind of thing it is
            -- ("Railway Company"), which the box's own title already conveys;
            -- only a national spirit's traits are worth a heading of their own.
            let namedTraits = id_category iidea == "country"
            traitmsg <- case id_traits iidea of
                Just arr -> do
                    let traitbare = mapMaybe getbaretraits arr
                    concatMapM (\t-> if not namedTraits then getLeaderTraits t else do
                        traitloc <- Doc.oneLine <$> getGameL10n t
                        traitmsg <- getLeaderTraits t
                        return [plainLine ("'''" <> traitloc <> "'''") traitmsg]) traitbare
                _-> return []
            modifier <- maybe (return []) ppOne (id_modifier iidea)
            targeted_modifier <-
                maybe (return []) (concatMapM handleTargetedModifier) (id_targeted_modifier iidea)
            research_bonus <- maybe (return []) ppOne (id_research_bonus iidea)
            equipment_bonus <- maybe (return []) ppOne (id_equipment_bonus iidea)
            return [Box (MsgEffectBox idea_loc ideaKey ideaIcon ideaDesc)
                        (traitmsg ++ modifier ++ targeted_modifier ++ research_bonus ++ equipment_bonus)
                        []]
