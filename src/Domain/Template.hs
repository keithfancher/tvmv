module Domain.Template
  ( defaultTemplate,
    populateDefaultTemplate,
    populateTemplate,
    populateTemplateWithYear,
    templateWithYear,
  )
where

import Data.Text qualified as T
import Domain.Show (Episode (..))
import Text.Printf (printf)

-- The start of a basic template system for output file names. Probably looks
-- pretty familiar if you've ever used a tool like EasyTag, etc.
--
-- Available tokens:
--
-- %n -> show name
-- %y -> show release year
-- %s -> zero-padded show season number
-- %e -> zero-padded show episode number
-- %t -> episode title
--
-- Note that there's no validation or customization or anything like that yet!
-- Just a start.

-- "[show name] - s[season#]e[ep#] - [ep name]"
-- e.g. "Buffy the Vampire Slayer - s04e10 - Hush"
defaultTemplate :: T.Text
defaultTemplate = "%n - s%se%e - %t"

-- "[show name]([show year]) - s[season#]e[ep#] - [ep name]"
-- e.g. "Buffy the Vampire Slayer (1997) - s04e10 - Hush"
templateWithYear :: T.Text
templateWithYear = "%n (%y) - s%se%e - %t"

-- Small helper function.
populateDefaultTemplate :: Episode -> T.Text
populateDefaultTemplate ep = populateTemplate ep defaultTemplate

-- More useful helper -- if year exists, use the "with year" template. If the
-- show doesn't have a year, fall back to the default template. Avoids ugly
-- stuff like empty parens and extra spaces.
populateTemplateWithYear :: Episode -> T.Text
populateTemplateWithYear ep = case year of
  Just _ -> populateTemplate ep templateWithYear
  Nothing -> populateTemplate ep defaultTemplate
  where
    year = episodeShowYear ep

-- Populate a given template with episode data.
populateTemplate :: Episode -> T.Text -> T.Text
populateTemplate ep template = withAllReplacements
  where
    withAllReplacements = T.replace "%t" (episodeName ep) withEpNum
    withEpNum = T.replace "%e" (zeroPad $ episodeNumber ep) withSeasonNum
    withSeasonNum = T.replace "%s" (zeroPad $ episodeSeasonNumber ep) withShowName
    withShowName = T.replace "%n" (episodeShowName ep) withYear
    withYear = T.replace "%y" (year (episodeShowYear ep)) template
    year Nothing = "" -- TODO: if Nothing, we'll get an extra space in output...
    year (Just y) = toText y

zeroPad :: Int -> T.Text
zeroPad num = T.pack $ printf "%02d" num

toText :: (Show a) => a -> T.Text
toText = T.pack . show
