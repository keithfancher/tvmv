module API.TMDB
  ( mapMovie,
    mapTvShow,
    tmdbApiWrapper,
    tmdbDefaultAPIKey,
    tmdbSettings,
  )
where

import API.Error (toAPIError)
import Data.Text qualified as T
import Data.Time.Calendar (Day, Year, toGregorian)
import Domain.API (APIConfig (..), APIKey, APIWrapper (..))
import Domain.Error (Error (..))
import Domain.Movie (Movie (..))
import Domain.Show (Episode (..), ItemId, Season (..), TvShow (..))
import Monad.Tvmv (Tvmv, mkTvmv)
import Network.API.TheMovieDB qualified as TMDB

-- An experiment in goodwill! Attempting to make tvmv easier to use, truly
-- zero-config, ready out-of-the-box.
--
-- I've registered a "default" TMDB API key and am committing it here. We'll
-- see if it gets abused! Worst case, I can always revoke it. And of course
-- users can still provide their own key if they start hitting rate limits or
-- whatever.
tmdbDefaultAPIKey :: APIKey
tmdbDefaultAPIKey = "4c871702a327405b7fabd61a3b63f583"

tmdbApiWrapper :: APIWrapper Tvmv
tmdbApiWrapper =
  APIWrapper
    { getShow = getShow',
      getSeason = getSeason',
      queryShows = queryShows',
      getMovie = getMovie',
      queryMovies = queryMovies'
    }

-- Get data for a single show. Note that this only fetches certain top-level
-- data for the show, it does NOT get all the season/episode data.
getShow' :: APIConfig -> ItemId -> Tvmv TvShow
getShow' apiConfig itemId = toTvmv apiConfig opDescription $ getShowTMDB itemId
  where
    opDescription = "fetch show data for ID: " <> toText itemId

-- Given the show data, we can pull down the data for a given season, and all
-- its episodes.
getSeason' :: APIConfig -> TvShow -> Int -> Tvmv Season
getSeason' apiConfig showData seasonNum = toTvmv apiConfig opDescription $ getSeasonTMDB showData seasonNum
  where
    opDescription = "fetch season " <> toText seasonNum <> " of " <> showInfo
    showInfo = "\"" <> showName showData <> "\" (ID: " <> toText (showId showData) <> ")"

-- Get list of shows from TMDB that match the given query. Again, this only
-- contains the top-level data for each returned show.
queryShows' :: APIConfig -> T.Text -> Tvmv [TvShow]
queryShows' apiConfig nameQuery = toTvmv apiConfig opDescription $ queryShowsTMDB nameQuery
  where
    opDescription = "search shows with query text \"" <> nameQuery <> "\""

-- Get data for a single movie.
getMovie' :: APIConfig -> ItemId -> Tvmv Movie
getMovie' apiConfig itemId = toTvmv apiConfig opDescription $ mapMovie <$> TMDB.fetchMovie itemId
  where
    opDescription = "fetch movie data for ID: " <> toText itemId

-- Get list of movies from TMDB that match the given query.
queryMovies' :: APIConfig -> T.Text -> Tvmv [Movie]
queryMovies' apiConfig nameQuery = toTvmv apiConfig opDescription $ map mapMovie <$> TMDB.searchMovies nameQuery
  where
    opDescription = "search movies with query text \"" <> nameQuery <> "\""

getShowTMDB :: ItemId -> TMDB.TheMovieDB TvShow
getShowTMDB itemId = do
  showData <- TMDB.fetchTV itemId
  return $ mapTvShow showData

getSeasonTMDB :: TvShow -> Int -> TMDB.TheMovieDB Season
getSeasonTMDB showData seasonNum = do
  seasonData <- TMDB.fetchTVSeason (showId showData) seasonNum
  -- We need to pass name and year along to the season/show mapping code below:
  let name = showName showData
  let year = showYear showData
  return $ mapTvSeason name year seasonData

queryShowsTMDB :: T.Text -> TMDB.TheMovieDB [TvShow]
queryShowsTMDB nameQuery = do
  tvdbShows <- TMDB.searchTV nameQuery
  return $ map mapTvShow tvdbShows

-- Run it! Requires an API key, and optionally a language.
runTMDB :: APIConfig -> TMDB.TheMovieDB a -> IO (Either TMDB.Error a)
runTMDB = TMDB.runTheMovieDB . tmdbSettings

-- Map our API config to TMDB's settings. If a language is set, TMDB returns
-- show and episode names in that language.
tmdbSettings :: APIConfig -> TMDB.Settings
tmdbSettings (APIConfig key lang) = (TMDB.defaultSettings key) {TMDB.tmdbLanguage = lang}

-- Map to our internal monad stack, converting errors along the way.
-- The `opDescription` parameter is used only in the case of errors, so we can
-- tell the user exactly what we *attempted* to do when we failed.
toTvmv :: APIConfig -> T.Text -> TMDB.TheMovieDB a -> Tvmv a
toTvmv apiConfig opDescription x = mkTvmv mappedResult
  where
    mappedResult = mapError opDescription <$> tmdbIO
    tmdbIO = runTMDB apiConfig x

-- Map Eithers to our internal Error type.
mapError :: T.Text -> Either TMDB.Error a -> Either Error a
mapError _ (Right r) = Right r
mapError opDescription (Left e) = Left $ appendOp $ toAPIError e
  where
    appendOp (APIError err) =
      APIError $ err <> "\nWhile attempting to " <> T.unpack opDescription
    appendOp otherError = otherError -- we don't care about non-API errors

-- Map from TMDB format to our internal domain. (Almost identical really, but
-- ours is a subset. Plus, mapping is always a sanity-saver.)
mapTvShow :: TMDB.TV -> TvShow
mapTvShow s =
  TvShow
    { showId = TMDB.tvID s,
      showName = tmdbName,
      showYear = tmdbYear,
      seasons = map mapSeason (TMDB.tvSeasons s),
      description = TMDB.tvOverview s,
      numberOfSeasons = TMDB.tvNumberOfSeasons s,
      numberOfEpisodes = TMDB.tvNumberOfEpisodes s,
      showUrl = Just $ buildUrl (TMDB.tvID s)
    }
  where
    tmdbName = TMDB.tvName s
    tmdbYear = getYear <$> TMDB.tvFirstAirDate s
    mapSeason = mapTvSeason tmdbName tmdbYear -- map with the given show data
    buildUrl showId = "https://www.themoviedb.org/tv/" <> toText showId

-- Same idea for movies. All we need from the release date is the year.
mapMovie :: TMDB.Movie -> Movie
mapMovie m =
  Movie
    { movieId = TMDB.movieID m,
      movieTitle = TMDB.movieTitle m,
      movieYear = getYear <$> TMDB.movieReleaseDate m,
      movieDescription = TMDB.movieOverview m,
      movieUrl = Just $ "https://www.themoviedb.org/movie/" <> toText (TMDB.movieID m)
    }

getYear :: Day -> Year
getYear day = year
  where
    (year, _, _) = toGregorian day

toText :: (Show a) => a -> T.Text
toText = T.pack . show

mapTvSeason :: T.Text -> Maybe Integer -> TMDB.Season -> Season
mapTvSeason name year s =
  Season
    { seasonNumber = TMDB.seasonNumber s,
      episodes = map mapEps (TMDB.seasonEpisodes s)
    }
  where
    mapEps = mapTvEpisode name year -- map with the given show data

-- We need to pass along show name and year, which are only included in the
-- top-level "TV Show" TMDB object. This makes everything way easier later.
mapTvEpisode :: T.Text -> Maybe Integer -> TMDB.Episode -> Episode
mapTvEpisode name year e =
  Episode
    { episodeNumber = TMDB.episodeNumber e,
      episodeName = TMDB.episodeName e,
      episodeSeasonNumber = TMDB.episodeSeasonNumber e,
      episodeShowName = name,
      episodeShowYear = year
    }
