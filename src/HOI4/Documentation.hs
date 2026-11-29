{-|
Module      : HOI4.Documentation
Description : What the game's own documentation says of its script

The game ships a @documentation@ folder beside its script, written out by the
game itself, listing every trigger, effect and modifier the engine knows. It is
the one place that says what the engine reads as opposed to what the game's
script happens to use, so it is read here to be checked against the tables this
program keeps by hand, and for the number of decimal places the game shows each
modifier to.

A game folder without the documentation (an old version, or a stand-in) leaves
all of this empty, and everything that asks falls back on the hand-kept tables.
-}
module HOI4.Documentation (
        GameDocs (..)
    ,   noGameDocs
    ,   readGameDocs
    ,   parseStatementNames
    ,   parseModifierPlaces
    ) where

import Control.Exception (IOException, try)
import Data.Char (isDigit, isLower)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath ((</>))

import SettingsTypes (Settings (..))

-- | What the game's documentation says.
data GameDocs = GameDocs
    {   docTriggers :: [Text]
        -- ^ Every trigger the engine knows, in the order documented.
    ,   docEffects :: [Text]
        -- ^ Every effect the engine knows.
    ,   docModifierPlaces :: HashMap Text Int
        -- ^ Every modifier the engine knows, with the number of decimal
        -- places the game shows its value to.
    } deriving (Show)

-- | The documentation of a game that has none.
noGameDocs :: GameDocs
noGameDocs = GameDocs [] [] HM.empty

-- | Read the documentation from the game's folder. It always belongs to the
-- game itself, never to a mod, since it describes the engine.
readGameDocs :: Settings -> IO GameDocs
readGameDocs settings = do
    triggers <- readDoc "triggers_documentation.md"
    effects <- readDoc "effects_documentation.md"
    modifiers <- readDoc "modifiers_documentation.md"
    return GameDocs
        { docTriggers = parseStatementNames triggers
        , docEffects = parseStatementNames effects
        , docModifierPlaces = parseModifierPlaces modifiers
        }
    where
        readDoc name = do
            result <- try (B.readFile (gamePath settings </> "documentation" </> name))
            return $ case result of
                Left (_ :: IOException) -> ""
                Right raw -> TE.decodeUtf8With lenientDecode raw

-- | The statements a documentation file describes. Each has a heading of its
-- own, @## has_war@, among headings for the scopes they are listed under,
-- which are told apart by not being a single script word.
parseStatementNames :: Text -> [Text]
parseStatementNames doc =
    [ name
    | line <- T.lines doc
    , Just name <- [T.stripEnd <$> T.stripPrefix "## " line]
    , not (T.null name)
    , T.all isNameChar name ]
    where isNameChar c = isLower c || isDigit c || c `elem` ("_@." :: String)

-- | The decimal places the documentation gives each modifier, which it writes
-- under the modifier's heading as @* Number with 2 decimal places@.
parseModifierPlaces :: Text -> HashMap Text Int
parseModifierPlaces = HM.fromList . go Nothing . T.lines
    where
        go _ [] = []
        go current (line : rest)
            | Just name <- T.stripPrefix "## " line = go (Just (heading name)) rest
            | Just name <- current
            , "decimal place" `T.isInfixOf` line
            , (digits : _) <- filter (T.all isDigit) (filter (not . T.null) (T.words line))
            = (name, read (T.unpack digits)) : go Nothing rest
            | otherwise = go current rest
        -- A modifier the game makes one of for each of something -- a resource,
        -- a unit -- is headed with an anchor in front of its pattern,
        -- @\<span id="..."\>\</span\>state_resource_cost_\<Resource\>@.
        heading name = T.strip $ case T.breakOnEnd "</span>" name of
            (_, pattern) -> pattern
