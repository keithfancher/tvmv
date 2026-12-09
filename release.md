# Release checklist

Mostly automated. A couple of (intentional) manual steps.

Manual testing:
- [ ] Run `make test` again, just for good measure.
- [ ] "Real" end-to-end tests as well, e.g.: `make smoke-test`.

Run the `release.sh` script (e.g. `./release.sh 0.7.1`), which will do the
following:
- [ ] Update version string in `package.yaml` (and run `stack build`
  afterwards to update the auto-generated `cabal` file as well).
- [ ] Update version string in `app/Version.hs`.
- [ ] Add new version string and date to `CHANGELOG.md` (rename the
  "Unreleased" section).
- [ ] Commit the above changes, then create a `git tag` at that commit for the
  new version. (Note: the script does NOT push the tag.)

Manually `git push` the new tag to trigger the automated release-building job,
which will do the following:
- [ ] Build binary releases: Linux, Mac (Intel and arm64), and Windows.
  Include the following in the release archives (tarballs for Mac and Linux,
  zip file for Windows):
    1. The `tvmv` binary, of course.
    2. Some docs: `README.md`, `CHANGELOG.md`, and `LICENSE`.
- [ ] Create a draft release on GitHub with new `CHANGELOG.md` entries and the
  freshly-built release archives.

...and two final manual steps:
- [ ] Proof-read and publish the draft release.
- [ ] Laugh and clap your hands.
