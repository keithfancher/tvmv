module Exec.Commands.Mv (mv) where

import API qualified
import Command (MvOptions (..), SearchKey (..), UserSearchTerms (..))
import Control.Monad (when)
import Control.Monad.Except (MonadError, liftEither, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Writer (MonadWriter)
import Data.List (intercalate, intersperse)
import Data.Text qualified as T
import Domain.API (APIWrapper)
import Domain.Error (Error (..))
import Domain.Movie (Movie (..))
import Domain.Rename (MatchedEpisodes, episodes, matchEpisodes, matchEpisodesAllowPartial, renameFilesWithTemplate, renameMovieFiles)
import Domain.Show (Episode (..), Season (..))
import Domain.Template (defaultTemplate, templateWithYear)
import Exec.Env (Env)
import Exec.Filter (filterFiles)
import Exec.Rename (RenameResult, runRenameOps)
import File.Dir (listFiles)
import File.Names (makePortable)
import Match (MatchResults (..), ParseResults (..), ParsedFile, matchParsedEpisodes, parseFilePaths)
import Print.Color (ColorText, asWarning, cyan, printColorLn)
import System.Directory (makeRelativeToCurrentDirectory)

-- Rename the files of a TV season, or of a movie. This puts the `mv` in tvmv!
mv ::
  (MonadIO m, MonadError Error m, MonadWriter [RenameResult] m) =>
  Env -> APIWrapper m -> MvOptions -> m ()
mv env withApi mvOptions =
  if isMovie
    then mvMovie env withApi mvOptions
    else mvSeason env withApi mvOptions
  where
    isMovie = (movie mvOptions)

-- Rename the files of a movie. Much simpler than the TV case: there's nothing
-- to parse and nothing to match, since every input file belongs to the one
-- movie the user has picked.
mvMovie ::
  (MonadIO m, MonadError Error m, MonadWriter [RenameResult] m) =>
  Env -> APIWrapper m -> MvOptions -> m ()
mvMovie env withApi mvOptions = do
  let (MvOptions maybeApiKey maybeLanguage force _noLog _partial unicodeFilenames _movie _includeYear userSearchTerms inFiles) = mvOptions

  -- No autodetection for movies (yet?), so the user has to tell us which one:
  movieSelection <- liftEither $ getMovieSelection userSearchTerms

  apiConfig <- API.resolveAPIConfig maybeApiKey maybeLanguage env

  filteredFiles <- liftIO $ listFiles inFiles >>= filterFiles
  when (null filteredFiles) $ throwError $ RenameError "No files to rename"

  putStrLn' "Fetching movie data from API"
  movieData <- case movieSelection of
    Name n -> API.searchMovieByName withApi apiConfig n
    Id i -> API.searchMovieById withApi apiConfig i

  -- As with episodes, the movie's title is "portable" by default:
  let niceMovieData = if unicodeFilenames then movieData else makePortableMovieTitle movieData

  renameOps <- liftEither $ renameMovieFiles niceMovieData filteredFiles
  runRenameOps renameOps (renameMsg renameOps) force
  where
    renameMsg ops =
      "Preparing to execute the following " <> colorNum (length ops) <> " rename operations...\n"

-- In movie mode the user must select a movie, and a season is meaningless.
getMovieSelection :: Maybe UserSearchTerms -> Either Error SearchKey
getMovieSelection Nothing = Left $ InvalidOptions "to rename a movie, tell tvmv which one with the '-n' or '-i' option. (You can get a movie's ID with `tvmv search -m`.)"
getMovieSelection (Just (UserSearchTerms _ (Just _))) = Left $ InvalidOptions "movies don't have seasons! The '-s' option can't be used with '-m'."
getMovieSelection (Just (UserSearchTerms selection Nothing)) = Right selection

-- Rename the files of a TV season.
mvSeason ::
  (MonadIO m, MonadError Error m, MonadWriter [RenameResult] m) =>
  Env -> APIWrapper m -> MvOptions -> m ()
mvSeason env withApi mvOptions = do
  let (MvOptions maybeApiKey maybeLanguage force _noLog _partial unicodeFilenames _movie includeYear userSearchTerms inFiles) = mvOptions

  -- Before doing anything, ensure we have an API key (and a valid language, if
  -- one is set) available:
  apiConfig <- API.resolveAPIConfig maybeApiKey maybeLanguage env

  -- Get the list of input files, parse out relevant season/episode data:
  filteredFiles <- liftIO $ listFiles inFiles >>= filterFiles
  let parseResults = parseFilePaths filteredFiles

  -- We need "search type" to know whether we actually care about parse
  -- failures or not. (If we're not parsing, we don't care!)
  let searchType = getSearchType userSearchTerms
  showParseFailures searchType parseResults
  let seasonSelection' = userSearchTerms >>= seasonSelection
  seasonNums <- getSeasonNums seasonSelection' parseResults

  -- Get the parsed show name. If there's not exactly one, we fail. (For now!
  -- Handling disparate TV shows in a single pass can come later.)
  parsedShowName <- getShowName searchType parseResults

  -- Fetch episode data from our configured API:
  printColorLn $ showFetchMessage seasonNums
  episodeData <- fetchEpisodeData (searchSeason apiConfig parsedShowName) seasonNums

  -- By default we make episode and show names "portable", aka Windows-friendly:
  let niceEpData = if unicodeFilenames then episodeData else makePortableEpNames episodeData

  -- Match API data with the list of input files, smartly or dumbly, based on
  -- whether the user has provided a season or we've parsed it out:
  matchedFiles <- case seasonSelection' of
    Just _ -> liftEither $ match niceEpData filteredFiles -- lexicographic sort, "dumb" matching
    Nothing -> autoMatchFiles (successes parseResults) niceEpData -- parsed filenames, "smart" matching

  -- Include year in output file name?
  let renameTemplate = if includeYear then templateWithYear else defaultTemplate

  -- Finally, actually rename the input files based on the API data:
  let renameOps = renameFilesWithTemplate renameTemplate matchedFiles
  runRenameOps renameOps (renameMsg renameOps) force
  where
    match = if allowPartial mvOptions then matchEpisodesAllowPartial else matchEpisodes
    renameMsg ops =
      "Preparing to execute the following " <> colorNum (length ops) <> " rename operations...\n"
    searchSeason c parsedName = case showSelection <$> userSearchTerms mvOptions of
      (Just (Name n)) -> API.searchSeasonByName withApi c n
      (Just (Id i)) -> API.searchSeasonById withApi c i
      -- Nothing provided, attempt to use parsed-out name:
      Nothing -> API.searchSeasonByName withApi c parsedName

-- Based on what data the user does and doesn't provide, we determine what
-- extra bits need parsing out, if any. This extra bit of mapping here (and
-- `getSearchType` below) means the user shouldn't ever have to explicitly
-- select a "mode" of operation -- "auto" or what have you -- they just give us
-- what they have and we do the rest.
data SearchType = ParseNameAndSeason | ParseSeason | NoParse

getSearchType :: Maybe UserSearchTerms -> SearchType
getSearchType Nothing = ParseNameAndSeason -- nothing provided, must parse everything
getSearchType (Just (UserSearchTerms _ Nothing)) = ParseSeason -- search key provided but no season
getSearchType (Just (UserSearchTerms _ (Just _))) = NoParse -- everything provided, no need to parse at all

-- Slightly neurotic? Nicer printing of the input seasons.
showFetchMessage :: [Int] -> ColorText
showFetchMessage seasons = case seasons of
  [s] -> base <> " " <> colorNum s -- e.g. "season 12"
  [f, s] -> base <> "s " <> colorNum f <> " and " <> colorNum s -- e.g. "seasons 12 and 13"
  threeOrMore -> base <> "s " <> withCommas threeOrMore -- e.g. "seasons 12, 13, 14"
  where
    base = "Fetching episode data from API for season"
    withCommas l = mconcat $ intersperse ", " $ map colorNum l

colorNum :: Int -> ColorText
colorNum = cyan . T.pack . show

-- Fetch data for the given seasons via the given API function, concat all
-- episodes of the resulting seasons into a single list.
fetchEpisodeData :: (Monad m) => (Int -> m Season) -> [Int] -> m [Episode]
fetchEpisodeData apiGetSeason seasonNumList = concatSeasonEps <$> mapM apiGetSeason seasonNumList
  where
    concatSeasonEps = concatMap Domain.Show.episodes

-- If there are any failed matches, we show them to the user but continue on.
-- If we get ZERO successful matches, however, the whole operation is a failure.
autoMatchFiles :: (MonadIO m, MonadError Error m) => [ParsedFile] -> [Episode] -> m MatchedEpisodes
autoMatchFiles parsedFiles epList = do
  let (MatchResults matchedEps f) = matchParsedEpisodes parsedFiles epList
  showMatchFailures f
  case Domain.Rename.episodes matchedEps of -- stupid ambiguous refs require this qualification :')
    [] -> throwError $ ParseError zeroMatchError
    _nonEmpty -> return matchedEps
  where
    zeroMatchError =
      "No parsed files matched the API episode data ... try using the `-s` flag to manually specify the correct season?"
    matchError = "\nFailed to match the following files with corresponding API episode data:"
    showMatchFailures [] = return ()
    showMatchFailures failures = asWarning $ printRelativeFiles failures matchError

-- If the user isn't actually requiring us to parse out data, we don't care if
-- there are parsing errors.
showParseFailures :: (MonadIO m) => SearchType -> ParseResults -> m ()
showParseFailures NoParse _ = return () -- No parsing means no failures
showParseFailures _ (ParseResults _ _ _ []) = return () -- No failures also means no failures!
showParseFailures _ (ParseResults _ _ _ failures) = asWarning $ printRelativeFiles failures errMsg
  where
    errMsg = "Failed to parse season/episode numbers from the following files:"

-- A helper to print a newline-delimited string of relative paths, given a list
-- of FilePaths. With a message at the top!
printRelativeFiles :: (MonadIO m) => [FilePath] -> String -> m ()
printRelativeFiles files msg = do
  putStrLn' msg
  f <- liftIO withNewLines
  putStrLn' $ f <> "\n"
  where
    withNewLines = intercalate "\n" <$> relativeFiles
    relativeFiles = mapM makeRelativeToCurrentDirectory files

-- If the user has specified a season, simply return that. In the case of
-- auto-detection, pull the seasons from the parsed input file list.
getSeasonNums :: (MonadError Error m) => Maybe Int -> ParseResults -> m [Int]
getSeasonNums (Just seasonNum) _ = return [seasonNum]
getSeasonNums Nothing parseResults = case seasonNumbers parseResults of
  [] -> throwError $ ParseError "Unable to parse season/episode data from any input files"
  nonEmpty -> return nonEmpty

-- Given the parse results and our search type, pull out a single show name, if
-- it exists. If anything other than exactly one show name exists, we fail. For now!
--
-- (Unless the user has provided us a show name, of course, in which case this
-- value doesn't matter.)
getShowName :: (MonadIO m, MonadError Error m) => SearchType -> ParseResults -> m T.Text
-- First, the name-parsing cases:
getShowName ParseNameAndSeason parseResults = case showNames parseResults of
  [] -> throwError $ ParseError "Unable to parse show name from episode files -- try specifying the name with the '-n' option"
  [exactlyOneName] -> do
    putStrLn' $ "Parsed out show name: '" <> T.unpack exactlyOneName <> "'"
    return exactlyOneName
  multiNames -> throwError $ ParseError $ "Multiple show names detected! (" <> show multiNames <> ") Sorry, but tvmv currently only supports operating on a single TV show at a time. (You can override the parsed name(s) with the '-n' option.)"
-- In the case where we're NOT parsing out the name, we don't actually care
-- what gets returned here.
-- TODO: This is wonky. We shouldn't even be calling this function if we're not
-- trying to parse out the name.
getShowName _ _ = return ""

-- Make episode and show names "portable", aka Windows-friendly. Remove/replace
-- fancy characters, watch for reserved filenames, etc.
makePortableEpNames :: [Episode] -> [Episode]
makePortableEpNames = map makePortableNames
  where
    makePortableNames e =
      e
        { episodeName = makeTextPortable (episodeName e),
          episodeShowName = makeTextPortable (episodeShowName e)
        }
    makeTextPortable = T.pack . makePortable . T.unpack

-- Same deal for a movie's title. One extra nicety first: a colon is by far
-- the most common "unportable" character in movie titles, and replacing it
-- alone gives us stuff like "Alien- Covenant". This gives us "Alien - Covenant".
makePortableMovieTitle :: Movie -> Movie
makePortableMovieTitle m = m {movieTitle = makeTextPortable (movieTitle m)}
  where
    makeTextPortable = T.pack . makePortable . T.unpack . T.replace ": " " - "

-- Wrapper for less lifting :')
putStrLn' :: (MonadIO m) => String -> m ()
putStrLn' = liftIO . putStrLn
