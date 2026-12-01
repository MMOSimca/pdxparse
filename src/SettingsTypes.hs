{- |
Module      : SettingsTypes
Description : The program's settings, and how a value is written into game text
-}
module SettingsTypes (
        L10n
    ,   CLArgs (..)
    ,   Settings (..)
    ,   setGameL10n
    ,   hoistErrors, hoistExceptions
    ,   LocArg (..)
    ,   LocColours (..)
    ,   formatLocValue
    ,   formatLocNumber
    ,   formatOwnNumber
    ,   locColourCodes
    ,   unfoldM, concatMapM
    ,   fromReaderT, toReaderT
    ,   unsnoc, safeLast, safeIndex
    ) where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Identity (Identity (..))
import Control.Monad.Reader (Reader, ReaderT (..), asks)
import Control.Monad.State (StateT (..))

import Data.Foldable (fold)
import Data.Maybe (fromMaybe)

import Data.Text (Text)
import qualified Data.Text as T
import Text.Shakespeare.I18N (Lang)

import Data.HashMap.Strict(HashMap)

import Data.Char (digitToInt, isDigit)

import Doc (doc2text)
import MessageTools (PPSep (..), fixedNumText)

import Yaml (L10n)

-- | Command line arguments.
data CLArgs
    = Paths
    | Version
    | Help
    | Nowait
    | SettingsFile FilePath -- ^ Read this settings file instead of the usual one.
    deriving (Show, Eq)

----------------------
-- Generic settings --
----------------------

-- | Program settings. This is read by readSettings in Main before any
-- game files are read, except for localization files.
data Settings = Settings {
        steamDir    :: FilePath -- ^ Parent of the Steam directory,
                                --   e.g. @/home/username/.local/share@ or
                                -- @C:\Program Files (x86)@
    ,   steamApps   :: FilePath -- ^ Steam apps directory under steamDir,
                                --   usually @Steam/steamapps/common@
    ,   gameFolder  :: String   -- ^ Folder under apps directory containing the
                                --   game files.  Usually the same as the
                                --   game's name, e.g. "Hearts of Iron IV".
    ,   gameOrModFolder  :: String
    ,   gameModPath  :: FilePath
    ,   gamePath    :: FilePath -- ^ Full path to game directory.
    ,   justLanguage :: String
    ,   language    :: Text     -- ^ Localization language code (e.g. \"en\")
    ,   languageFolder :: FilePath  -- ^ used to find folder
    ,   languageS   :: String   -- ^ Output language code, as String for easy
                                --   manipulation of FilePaths.
    ,   gameVersion :: Text     -- ^ Version of the game (e.g. \"1.22\")
    ,   gameInterface :: HashMap Text Text     -- ^ Image name hashmap for pairing imagecodenames to actual imagenames
    ,   gameL10n    :: L10n     -- ^ Game localization table. See "Yaml" for
                                --   the definition of this type.
    ,   gameL10nKeys :: [Text]
    ,   gameBuildingKeys :: [Text] -- ^ Script keys of the game's buildings,
                                   --   filled in once the building definitions
                                   --   have been read. The message renderer
                                   --   needs them to recognise building names
                                   --   in localized text and show the building's
                                   --   icon instead.
    ,   langs       :: [Lang]   -- ^ Preferential list of output languages.
                                --   Currently only \"en\" is supported.
    ,   settingsFile :: FilePath -- ^ Path to @settings.yaml@.
    ,   inlineScriptLimit :: Int -- ^ How large the body of a named block of
                                 --   script -- a scripted effect or trigger --
                                 --   may be, counted in statements, for it to be
                                 --   written out where it is invoked.
    ,   collapseLargeScripts :: Bool -- ^ Whether a body over that size is put
                                 --   into a block the reader can unfold. When
                                 --   it is not, such a block is left as the
                                 --   name it is invoked by.
    ,   reportGameText :: Bool   -- ^ Whether to report how statements come
                                 --   to be written in the game's own words:
                                 --   which of its negated keys nothing uses
                                 --   yet, and how each condition written as
                                 --   not holding was worded.
    }

-- | Set the game localization table. Used by "Settings".
setGameL10n :: Settings -> L10n -> [Text] -> HashMap Text Text -> Settings
setGameL10n settings l10n l10nkeys interface = settings { gameL10n = l10n, gameL10nKeys = l10nkeys, gameInterface = interface}

-- | Convert an action wrapping errors (the @'Either' e@ monad) into one
-- returning 'Either'.
hoistErrors :: Monad m => StateT s (ReaderT r (Either e)) a -> StateT s (ReaderT r m) (Either e a)
hoistErrors (StateT rd) =
    StateT $ \settings ->
        ReaderT $ \st -> case runReaderT (rd settings) st of
            Left err -> return (Left err, settings)
            Right (res, settings') -> return (Right res, settings')

-- | Convert an action wrapping exceptions (the @'ExceptT' e m@ monad, for
-- some monad @m@) into one returning 'Either'.
hoistExceptions :: Monad m => StateT s (ReaderT r (ExceptT e m)) a -> StateT s (ReaderT r m) (Either e a)
hoistExceptions (StateT rd) =
    StateT $ \settings ->
        ReaderT $ \st -> do
            result <- runExceptT (runReaderT (rd settings) st)
            case result of
                Left e -> return (Left e, settings)
                Right (r, settings') -> return (Right r, settings')

-- | How a localization's colours are carried over into wiki text.
data LocColours
    = GameColours
        -- ^ As the game writes them, for text shown the way the game shows
        -- it. Its highlight comes out green, as good news does on the wiki.
    | SentenceColours
        -- ^ For a line written in the game's words in place of one of ours.
        -- The game highlights the term a sentence is about, which the wiki
        -- picks out with bold rather than with the green it keeps for good
        -- news, so the highlight is written as the game's yellow, which comes
        -- out bold. A value the wiki writes with a template of its own -- a
        -- flag, a state -- is not coloured at all, not even where the game
        -- colours everything that stands in its place.

-- | A value to write into one of a localization's placeholders. Text goes in as
-- it is; a number is written the way the placeholder asks for it, which is the
-- only place that says how it is meant to be read.
data LocArg
    = LocText Text
    | LocNum Double
    | LocWiki Text
        -- ^ Text already written the way the wiki writes the value, such as a
        -- flag or a state template. It goes in as it is and is never coloured.

-- | Apply the format a placeholder asks for, given as the characters after its
-- @|@: a colour for the value, and for a number how to write it. See
-- 'formatLocNumber' for the latter.
formatLocValue :: LocColours -> Maybe Text -> LocArg -> Text
formatLocValue colours mfmt arg = case colour of
    Just col -> "{{color|" <> T.singleton (sentenceColour col) <> "|" <> body <> "}}"
    Nothing -> body
    where
        fmt = fromMaybe "" mfmt
        body = case arg of
            LocText t -> capitalised t
            LocNum n -> formatLocNumber fmt n
            LocWiki t -> capitalised t
        -- A @U@ asks for the value to start with a capital, as where it opens
        -- the sentence. That goes for a value written the wiki's way too, where
        -- it opens with a word: "our country", but not a template or a tag.
        capitalised t
            | T.any ('U' ==) fmt = T.toUpper (T.take 1 t) <> T.drop 1 t
            | otherwise = t
        -- A colour named outright wins; failing that, a @+@ asks for the colour
        -- that says whether a number is good news, which only a number has.
        colour = case arg of
            LocWiki _ -> Nothing
            _ -> case T.find (`elem` locColourCodes) fmt of
                Just col -> Just col
                Nothing -> case arg of
                    LocNum n | T.any (`elem` ("+-" :: String)) fmt -> Just $ case compare (goodSign * n) 0 of
                        LT -> 'R'
                        EQ -> 'Y'
                        GT -> 'G'
                    _ -> Nothing
        -- Most values are good news when they go up, but some are named for the
        -- trouble they measure and marked with a @-@ in place of the @+@, e.g. a
        -- resource penalty.
        goodSign = if T.any ('-' ==) fmt then -1 else 1
        -- See 'SentenceColours'.
        sentenceColour 'H' | SentenceColours <- colours = 'Y'
        sentenceColour c = c

-- | Write a number the way a placeholder's format asks for it. A digit says how
-- many decimal places to write it to. A @%@ marks a factor to be read as a
-- percentage, so it is scaled; @%%@ marks a value that is a percentage already
-- and only needs the percent sign on it. An @=@ asks for the number to be
-- written as a change, so the sign goes on it even when it is positive. The
-- @+@ and @-@ that usually stand beside it colour the number rather than sign
-- it (see 'formatLocValue'): the game writes a count of battles lost as @0-@,
-- red and unsigned.
--
-- A @*@ or @^@ asks for a large number to be shortened, the way the game shows
-- manpower in thousands. The wiki writes such a number out in full, so the
-- decimal places a digit asks for alongside it are not wanted either.
--
-- A percentage whose format names no number of places is written to two, which
-- is what the game does with one: it shows a gain of 0.05 stability, written
-- with @$VAL|+=%$@, as @+5.00%@. Any other number with no digit in its format
-- is written to as many places as it has, since the game hands most of those
-- over as whole numbers -- a skill level, written with @$VAL|+$@, is @+1@.
formatLocNumber :: Text -> Double -> Text
formatLocNumber = formatNumberWith (Just 2)

-- | As 'formatLocNumber', for a format of our own rather than one of the
-- game's: a percentage with no digit in its format is written to as many
-- places as it has, as every other number is.
formatOwnNumber :: Text -> Double -> Text
formatOwnNumber = formatNumberWith Nothing

-- | Write a number the way a format asks for it, given the number of places a
-- percentage is written to where the format does not say.
formatNumberWith :: Maybe Int -> Text -> Double -> Text
formatNumberWith percentPlaces fmt n = sign <> written <> pcSign
    where
        percents = T.count "%" fmt
        pcSign = if percents > 0 then "%" else ""
        scaled = if percents == 1 then n * 100 else n
        shortened = T.any (`elem` ("*^" :: String)) fmt
        written = case (T.find isDigit fmt, percentPlaces) of
            -- The game shortens such a number to thousands or millions. With
            -- places to write those to it is shortened here as well, and
            -- without them it is written in full, which says more.
            (Just d, _) | shortened, abs scaled >= 1000 ->
                let places = digitToInt d
                    -- Rounded to those places, as the game rounds it, so that
                    -- 749,999 is 750.00K.
                    rounded x = fromIntegral (round (x * 10 ^ places) :: Integer) / 10 ^ places :: Double
                    thousands = rounded (scaled / 1000)
                in if abs thousands >= 1000
                    then fixedNumText places (rounded (scaled / 1000000)) <> "M"
                    else fixedNumText places thousands <> "K"
            _ | shortened -> doc2text (ppNumSep scaled)
            (Just d, _) -> fixedNumText (digitToInt d) scaled
            (Nothing, Just places) | percents > 0 -> fixedNumText places scaled
            _ -> doc2text (ppNumSep scaled)
        sign = if scaled > 0 && T.any ('=' ==) fmt then "+" else ""

-- | The colour codes the localization writes, whether after a @§@ or inside a
-- placeholder's format.
locColourCodes :: String
locColourCodes = "YGRHLTWObgB"

-- Misc. utilities

-- | As 'Data.List.unfoldr', but argument is monadic.
unfoldM :: Monad m => (a -> m (Maybe (b, a))) -> a -> m [b]
unfoldM f = go where
    go x = do
        res <- f x
        case res of
            Nothing -> return []
            Just (next, x') -> do
                rest <- go x'
                return (next:rest)

-- | Extract the embedded monadic value from a ReaderT.
fromReaderT :: ReaderT r m a -> Reader r (m a)
fromReaderT mx = asks (runReaderT mx)

-- | Embed a monadic value in a ReaderT.
toReaderT :: Reader r (m a) -> ReaderT r m a
toReaderT mx = ReaderT (runIdentity . runReaderT mx)

-- | As 'Data.List.concatMap', but generalized to arbitrary Traversables and
-- the function passed in is monadic.
concatMapM :: (Monad m, Traversable t, Monoid (t b)) => (a -> m (t b)) -> t a -> m (t b)
concatMapM f = fmap fold . mapM f

-- | Find the last element of a list and chop it off, returning it along with
-- the rest of the list.
unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc xs = Just (case unsnoc' [] xs of (xs', x) -> (reverse xs', x)) where
    unsnoc' _   [] = error "impossible: unsnoc' _ []"
    unsnoc' acc [x] = (acc, x)
    unsnoc' acc (x:xs) = unsnoc' (x:acc) xs

-- | Find the last element of a list.
safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast [x] = Just x
safeLast (_:xs) = safeLast xs

-- | Find the nth element of a list (zero-based).
safeIndex :: Int -> [a] -> Maybe a
safeIndex _ [] = Nothing
safeIndex n _ | n < 0 = Nothing
safeIndex 0 (x:_) = Just x
safeIndex n (_:xs) = safeIndex (pred n) xs
