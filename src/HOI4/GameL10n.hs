{-|
Module      : HOI4.GameL10n
Description : The game's localization and interface tables, looked up as they are

These give a text back as the game has it, with its colour codes and its
references to other keys worked out, but with the names the game looks up for
itself as it draws the text left unfilled. "HOI4.Localization" wraps the lookups
here so that those are filled in as well, and is what a handler should import.
-}
module HOI4.GameL10n (
        handleLocFormatArgs
    ,   handleLocFormatArgsWith
    ,   getGameL10n
    ,   getGameL10nRaw
    ,   locPlaceholders
    ,   getGameL10nArgs
    ,   getGameL10nDefault
    ,   getGameL10nIfPresent
    ,   getGameInterface
    ,   getGameInterfaceNamed
    ,   getGameInterfaceIfPresent
    ) where

import Debug.Trace (trace)

import Control.Applicative (Alternative (..), optional)
import Control.Monad.State (gets)

import Data.Attoparsec.Text (Parser, (<?>))
import qualified Data.Attoparsec.Text as Ap
import Data.Char (isAlpha)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

import SettingsTypes (Settings (..), LocArg (..), LocColours (..), formatLocValue)
import HOI4.Types (PPT, getSettings)
import Yaml (L10nLang, LocEntry (..))

data FormattedTextFragment
  = PlainText Text -- ^ unformatted text and text that isn't handled
  | ColoredText Text FormatText -- ^ contains the color key and text that is formatted using §
  | IconText Text -- ^ key to text icon using £
  | KeyText Text (Maybe Text) -- ^ contains text enclosed by $ for EU4 it's scalar identifiers for HOI4 it's another localization key,
                 --   $$ is for the actual dollar sign being displayed. A placeholder may ask for
                 --   a format after a @|@, e.g. @$STATE|Y$@, see 'formatLocValue'.

type FormatText = [FormattedTextFragment]

-- | Get the current game language.
getCurrentLang :: Monad m => PPT m L10nLang
getCurrentLang = gets (HM.findWithDefault HM.empty . language . getSettings) <*> gets (gameL10n . getSettings)

-- | Remove or handle formatting markers from a localisation text.
-- £ and § are used for text icons and colors respectively,
-- $ is used for nested localization keys.
handleLocFormat :: Monad m => Text -> PPT m Text
handleLocFormat = handleLocFormatArgs HM.empty

-- | As 'handleLocFormat', but with values for the arguments the text names.
-- Most localization stands on its own, and its @$NAME$@ placeholders are keys to
-- other localization; a tooltip that is written with arguments
-- (@custom_effect_tooltip = { localization_key = … STATE = … }@) says in the
-- script what to put in each of its own placeholders instead.
handleLocFormatArgs :: Monad m => HashMap Text LocArg -> Text -> PPT m Text
handleLocFormatArgs = handleLocFormatArgsWith GameColours

-- | As 'handleLocFormatArgs', carrying the text's colours over as asked.
handleLocFormatArgsWith :: Monad m =>
    LocColours -> HashMap Text LocArg -> Text -> PPT m Text
handleLocFormatArgsWith colours args t = case parseFormat t of
    Left err -> return $ trace ("parse failed on: " ++ err) t
    Right tformat -> mconcat <$> traverse (unpackTextfragment colours args) tformat

unpackTextfragment :: Monad m =>
    LocColours -> HashMap Text LocArg -> FormattedTextFragment -> PPT m Text
unpackTextfragment colours args = \case
    PlainText t -> return t
    ColoredText _ [KeyText k _]
        | SentenceColours <- colours
        , Just (LocWiki val) <- HM.lookup k args
        -> return val
    ColoredText k t -> do
        thandled <- mconcat <$> traverse (unpackTextfragment colours args) t
        let k' = case colours of
                SentenceColours | k == "H" -> "Y"
                _ -> k
        return $ "{{color|" <> k' <> "|" <> thandled <> "}}"
    IconText k -> do
        let kpref = if "GFX_" `T.isPrefixOf` k then k else "GFX_" <> k
        gfx <- getGameInterfaceIfPresent kpref
        case gfx of
            Just f -> return $ "[[File:" <> f <> ".png|22px]]"
            Nothing -> return $ "£" <> k
    KeyText k mfmt -> case HM.lookup k args of
        Just val -> return $ formatLocValue colours mfmt val
        Nothing -> do
            mloc <- getGameL10nIfPresent k
            case mloc of
                Just t -> return $ formatLocValue colours mfmt (LocText t)
                -- A placeholder that asks for a format is a slot for a value the
                -- game works out as it draws the text, and the words around it
                -- are written to be read with the value in place. Where we have
                -- no value to put there, leaving the slot empty reads better than
                -- printing the name of it -- and script that borrows one of these
                -- texts often writes the value itself, just after the slot.
                Nothing | isJust mfmt -> return ""
                        | otherwise -> return $ "$" <> k <> "$"

-- | The text a localization key comes to as the game writes it -- placeholders,
-- colour codes and all -- if the language has the key.
getGameL10nRaw :: Monad m => Text -> PPT m (Maybe Text)
getGameL10nRaw key = fmap content . HM.lookup key <$> getCurrentLang

-- | The names of the @$NAME$@ placeholders a text is written with.
locPlaceholders :: Text -> [Text]
locPlaceholders = either (const []) (concatMap names) . parseFormat
    where
        names (KeyText k _) = [k]
        names (ColoredText _ t) = concatMap names t
        names _ = []

parseFormat :: Text -> Either String FormatText
parseFormat = Ap.parseOnly parseFormat'

parseFormat' :: Parser FormatText
parseFormat' = many (PlainText  <$> Ap.takeWhile1 (not . \c -> '§' == c || '£' == c || '$' == c)
        <|> PlainText   <$> (Ap.string "$$" *> "$")
        <|> ColoredText <$> colKey <*> colText
        <|> uncurry KeyText <$> keyText
        <|> IconText    <$> iconText)
    <?> "format characters"

colKey :: Parser Text
colKey = "§" *> (T.singleton <$> Ap.satisfy (Ap.inClass "a-zA-Z0-9"))

colText :: Parser FormatText
colText = many (PlainText <$> Ap.takeWhile1 (not . \c -> '§' == c || '£' == c || '$' == c)
        <|> PlainText   <$> (Ap.string "$$" *> "$")
        <|> ColoredText <$> colKey <*> colText
        <|> uncurry KeyText <$> keyText
        <|> IconText    <$> iconText) <* Ap.option "e" (Ap.string "§!")

-- | A @$NAME$@ placeholder, with the format it asks for if it names one:
-- @$NAME|Y$@ wants its text in yellow. The format is kept rather than dropped
-- because a placeholder that is not recognised as one takes the rest of the
-- text down with it -- nothing else in 'parseFormat'' can begin with a @$@, so
-- the parse stops there and everything after is lost. So every character the
-- game's formats are written with is taken, including the @^@ of
-- @$VALUE|^+1$@ and the @~@ of @$VALUE|~2H$@, whose meaning is not known and
-- which is otherwise ignored.
keyText :: Parser (Text, Maybe Text)
keyText = (,) <$> ("$" *> Ap.takeWhile1 (Ap.inClass "a-zA-Z._0-9-"))
              <*> optional (Ap.char '|' *> Ap.takeWhile (Ap.inClass "a-zA-Z0-9%+*=.|~^-"))
              <* Ap.char '$'

iconText :: Parser Text
iconText = "£" *> Ap.takeWhile1 (Ap.inClass "a-zA-Z._0-9|-")
    <* Ap.option 'e' (Ap.satisfy (not . \c -> isAlpha c || Ap.isHorizontalSpace c)) -- can be end of line or a special character directly after the key

-- | Get the localization string for a given key. If it doesn't exist, use the
-- key itself.
getGameL10n :: Monad m => Text -> PPT m Text
getGameL10n key = getGameL10nDefault key key

-- | Get the localization string for a given key, substituting the given values
-- for the arguments it names. If it doesn't exist, use the key itself.
getGameL10nArgs :: Monad m =>
    HashMap Text LocArg -> Text -> PPT m Text
getGameL10nArgs args key =
    handleLocFormatArgs args . content . HM.findWithDefault (LocEntry 0 key) key
        =<< getCurrentLang

-- | Get the localization string for a given key. If it doesn't exist, use the
-- given default (the first argument) instead.
getGameL10nDefault :: Monad m => Text -> Text -> PPT m Text
getGameL10nDefault def key = handleLocFormat . content . HM.findWithDefault (LocEntry 0 def) key =<< getCurrentLang

-- | Get the localization string for a given key, if it exists.
getGameL10nIfPresent :: Monad m => Text -> PPT m (Maybe Text)
getGameL10nIfPresent key = traverse handleLocFormat . fmap content . HM.lookup key =<< getCurrentLang

-- | Get the image name for a given key. If it doesn't exist, use the
-- given default (the first argument) instead.
getGameInterface :: Monad m => Text -> Text -> PPT m Text
getGameInterface def key = do
    gfx <- gets (gameInterface . getSettings)
    return $ HM.findWithDefault def key gfx

-- | As 'getGameInterface', falling back on what the image would have been
-- called. A key the game defines no sprite for is script asking for a picture
-- the game does not have, and naming the picture it asked for points at what is
-- missing; a stand-in picture only hides it. The game names a sprite for its
-- image with @GFX_@ on the front, so taking that off gives the image back.
getGameInterfaceNamed :: Monad m => Text -> PPT m Text
getGameInterfaceNamed key = getGameInterface (fromMaybe key (T.stripPrefix "GFX_" key)) key

-- | Get the image name for a given key, if it exists.
getGameInterfaceIfPresent :: Monad m => Text -> PPT m (Maybe Text)
getGameInterfaceIfPresent key = do
    gfx <- gets (gameInterface . getSettings)
    return $ HM.lookup key gfx
