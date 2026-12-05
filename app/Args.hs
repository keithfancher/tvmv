module Args (cliOptParser) where

import Command (Command (..), MvOptions (..), SearchKey (..), SearchOptions (..), UndoOptions (..), UserSearchTerms (..))
import Data.Text qualified as T
import Domain.API (APIKey, LanguageCode)
import Options.Applicative
import Version (currentVersion)

cliOptParser :: ParserInfo Command
cliOptParser =
  info
    (commandParser <**> helper)
    ( fullDesc
        <> header ("tvmv: Bulk-rename your TV episode files with minimal fuss. (v" <> currentVersion <> ")")
        <> progDesc "For help with a specific command, run: tvmv [COMMAND] -h"
    )

commandParser :: Parser Command
commandParser =
  subparser
    ( command
        "mv"
        ( info
            (mvCommandParser <**> helper)
            (progDesc "Rename the files for a TV season (or a movie!) using API data")
        )
        <> command
          "search"
          ( info
              (searchCommandParser <**> helper)
              (progDesc "Query the configured API for TV show (or movie!) data")
          )
        <> command
          "undo"
          ( info
              (undoCommandParser <**> helper)
              (progDesc "Undo a previously-run rename operation")
          )
    )

mvCommandParser :: Parser Command
mvCommandParser = Mv <$> mvOptionsParser

searchCommandParser :: Parser Command
searchCommandParser = Search <$> searchOptionsParser

undoCommandParser :: Parser Command
undoCommandParser = Undo <$> undoOptionsParser

mvOptionsParser :: Parser MvOptions
mvOptionsParser =
  MvOptions
    <$> apiKeyParser
    <*> languageParser
    <*> forceFlagParser
    <*> noLogFlagParser
    <*> allowPartialParser
    <*> unicodeFilenamesParser
    <*> movieFlagParser
    <*> includeYearFlagParser
    <*> userSearchTermsParser
    <*> filePathsParser

-- Fully optional. If no search terms specified, tvmv will try to parse out
-- show name, season number, etc. Previously known as "auto" mode.
userSearchTermsParser :: Parser (Maybe UserSearchTerms)
userSearchTermsParser =
  optional $
    UserSearchTerms
      <$> searchKeyParser
      <*> maybeSeasonNumberParser

searchKeyParser :: Parser SearchKey
searchKeyParser = nameParser <|> idParser

nameParser :: Parser SearchKey
nameParser =
  Name
    <$> strOption
      ( long "name"
          <> short 'n'
          <> metavar "SHOW_NAME"
          <> help "The show name, or a fragment of the show name. We'll search the API with this query and use the first matching result to get show data. (With `-m`, the movie name.)"
      )

idParser :: Parser SearchKey
idParser =
  Id
    <$> option
      auto
      ( long "id"
          <> short 'i'
          <> metavar "SHOW_ID"
          <> help "If you have the show's unique ID, you can search with that directly, rather than using its name. (You can get a show's ID with `tvmv search`.) With `-m`, the movie's ID."
      )

maybeSeasonNumberParser :: Parser (Maybe Int)
maybeSeasonNumberParser =
  optional $
    option
      auto
      ( long "season"
          <> short 's'
          <> help "The season number for the files you're renaming. tvmv operates in units of seasons."
          <> metavar "SEASON_NUM"
      )

apiKeyParser :: Parser (Maybe APIKey)
apiKeyParser =
  option
    maybeApiKeyReader
    ( long "api-key"
        <> short 'k'
        <> metavar "API_KEY"
        <> help "Your TMDB API key. You can also pass this in via an env var or a file -- see the README for details!"
        <> value Nothing -- If not specified, it's Nothing
    )

languageParser :: Parser (Maybe LanguageCode)
languageParser =
  option
    maybeLanguageReader
    ( long "language"
        <> short 'l'
        <> metavar "LANG"
        <> help "Language for show and episode names: a two-letter language code, optionally followed by a country code (e.g. `it` or `it-IT`). Defaults to English. You can also set this via an env var or a file -- see the README for details!"
        <> value Nothing -- If not specified, it's Nothing
    )

forceFlagParser :: Parser Bool
forceFlagParser =
  switch
    ( long "force"
        <> short 'f'
        <> help "Do not wait for user confirmation before renaming files. (By default, tvmv will ask you before it makes any file changes.)"
    )

noLogFlagParser :: Parser Bool
noLogFlagParser =
  switch
    ( long "no-log"
        <> short 'x'
        <> help "Do not write a log of rename operations. (Note that without a log, you can't use the `undo` command.)"
    )

allowPartialParser :: Parser Bool
allowPartialParser =
  switch
    ( long "allow-partial"
        <> short 'p'
        <> help "Allow mismatched number of episodes/files. (i.e. you have an incomplete set of files.) See README for more details."
    )

unicodeFilenamesParser :: Parser Bool
unicodeFilenamesParser =
  switch
    ( long "unicode-filenames"
        <> short 'u'
        <> help "Allow full unicode set of characters in resulting filenames. (By default, tvmv will create portable, Windows-friendly, ASCII-only filenames.)"
    )

movieFlagParser :: Parser Bool
movieFlagParser =
  switch
    ( long "movie"
        <> short 'm'
        <> help "Work with movies rather than TV shows. For `mv`, the input files are renamed to the movie's title and year, and you must pick the movie with `-n` or `-i`."
    )

includeYearFlagParser :: Parser Bool
includeYearFlagParser =
  switch
    ( long "year"
        <> short 'y'
        <> help "Include a show's year in output filenames. (e.g. \"Buffy (1997)\" instead of just \"Buffy\".) Year is always included with movie filenames."
    )

maybeApiKeyReader :: ReadM (Maybe APIKey)
maybeApiKeyReader = maybeTextReader

-- Validated later, along with any language from the env var or file.
maybeLanguageReader :: ReadM (Maybe LanguageCode)
maybeLanguageReader = maybeTextReader

maybeTextReader :: ReadM (Maybe T.Text)
maybeTextReader = eitherReader $ \case
  "" -> Right Nothing
  anythingNonEmpty -> Right $ Just $ T.pack anythingNonEmpty

-- One directory OR zero or more file paths. If zero, operate on all files in current dir.
filePathsParser :: Parser [FilePath]
filePathsParser =
  many -- `many` == "zero or more"
    ( argument
        str
        ( metavar "DIR_PATH|FILES"
            <> help "If omitted, tvmv will operate on all files in the current directory. Otherwise, you can specify EITHER a single directory OR a set of files (via globbing or whatever else)."
        )
    )

searchOptionsParser :: Parser SearchOptions
searchOptionsParser =
  SearchOptions
    <$> apiKeyParser
    <*> languageParser
    <*> movieFlagParser
    <*> argument
      str
      ( metavar "SHOW_NAME"
          <> help "The show (or movie) name, or a fragment of the name."
      )

undoOptionsParser :: Parser UndoOptions
undoOptionsParser =
  UndoOptions
    <$> forceFlagParser
    <*> argument
      maybeLogFileReader
      ( metavar "TVMV_LOG_FILE"
          <> help "A log file from a previous rename operation. If omitted, tvmv will look for the MOST RECENT log file in the CURRENT directory."
          <> value Nothing
      )

maybeLogFileReader :: ReadM (Maybe FilePath)
maybeLogFileReader = eitherReader $ \case
  "" -> Right Nothing
  anythingNonEmpty -> Right $ Just anythingNonEmpty
