module Domain.TemplateSpec (spec) where

import Data.Text qualified as T
import Domain.Show (Episode (..))
import Domain.Template
import Test.Hspec

spec :: Spec
spec = do
  describe "populateTemplate" $ do
    it "populates the default template correctly for an episode" $ do
      populateTemplate hushEp defaultTemplate `shouldBe` "Buffy the Vampire Slayer - s04e10 - Hush"

    it "populates the default template correctly for an episode with no year" $ do
      populateTemplate hushEpWithoutYear defaultTemplate `shouldBe` "Buffy the Vampire Slayer - s04e10 - Hush"

    it "zero-pad the season and episode numbers" $ do
      populateTemplate welcomeEp defaultTemplate `shouldBe` "Buffy the Vampire Slayer - s01e01 - Welcome to the Hellmouth"

    it "populates the 'with year' template correctly for an episode" $ do
      populateTemplate hushEp templateWithYear `shouldBe` "Buffy the Vampire Slayer (1997) - s04e10 - Hush"

    it "populates the 'with year' template correctly for an episode with no year" $ do
      -- This obviously looks weird and broken, but for now it's what we expect in this case!
      populateTemplate hushEpWithoutYear templateWithYear `shouldBe` "Buffy the Vampire Slayer () - s04e10 - Hush"

  describe "populateDefaultTemplate" $ do
    it "populates the default template correctly for an episode" $ do
      populateDefaultTemplate hushEp `shouldBe` "Buffy the Vampire Slayer - s04e10 - Hush"

  describe "populateTemplateWithYear" $ do
    it "populates the 'with year' template correctly for an episode" $ do
      populateTemplateWithYear hushEp `shouldBe` "Buffy the Vampire Slayer (1997) - s04e10 - Hush"

    it "falls back to default template if episode is missing year" $ do
      populateTemplateWithYear hushEpWithoutYear `shouldBe` "Buffy the Vampire Slayer - s04e10 - Hush"

buffy :: T.Text
buffy = "Buffy the Vampire Slayer"

buffyYear :: Maybe Integer
buffyYear = Just 1997

welcomeEp :: Episode
welcomeEp =
  Episode
    { episodeNumber = 1,
      episodeName = "Welcome to the Hellmouth",
      episodeSeasonNumber = 1,
      episodeShowName = buffy,
      episodeShowYear = buffyYear
    }

hushEp :: Episode
hushEp =
  Episode
    { episodeNumber = 10,
      episodeName = "Hush",
      episodeSeasonNumber = 4,
      episodeShowName = buffy,
      episodeShowYear = buffyYear
    }

hushEpWithoutYear :: Episode
hushEpWithoutYear = hushEp {episodeShowYear = Nothing}
