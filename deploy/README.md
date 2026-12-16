# Publishing the metaboTypeR beta

The beta runs on **Posit Connect Cloud** (free plan). Testers open a link in
their browser; nothing to install. The same app also runs on any computer with
`metaboTypeR::launch_metaboTypeR()`.

## What gets published

`deploy/deploy_beta.R` uploads only what the app needs: `app.R`,
`DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R/`, `data/` and `inst/`. The
`validation/` folder (the burn raw files, metadata and DEXA), `tests/`, the
renv library and local settings are **not** uploaded. Testers who want an
example use the simulated data built into the app.

`app.R` loads the package from those files and starts the app with:

- a **beta banner** and a **Report a problem** link,
- an **About** page with testing steps and how uploads are handled,
- **Try with example data** and **Example files** on the Import tab,
- uploads up to 200 MB and capped bootstrap resamples (50 for drivers, 2000
  for mediation), so one tester cannot hold the shared server for long.

## One-time setup

1. **Connect Cloud account.** Sign up at <https://connect.posit.cloud> (free).
2. **Feedback link.** Testers report problems as GitHub issues. Add the
   repository and its issues page to `DESCRIPTION` (the About page also uses
   `URL` to show testers how to install the package):

   ```
   URL: https://github.com/<owner>/metaboTypeR
   BugReports: https://github.com/<owner>/metaboTypeR/issues
   ```

   If the metaboTypeR repository is private, testers cannot open issues there:
   either make it public (first check that `validation/` and any unpublished
   data are not in it, including its history), or create a small public
   repository just for beta feedback and use its issues page.
3. **Publishing tools**, in the package folder with the renv project active:

   ```r
   install.packages(c("rsconnect", "pkgload"))
   renv::snapshot()          # records them in renv.lock
   ```

## Publish or update

From the package folder:

```r
source("deploy/deploy_beta.R")
```

The first time, a browser opens to link your Connect Cloud account. If you
also have other publishing accounts (e.g. shinyapps.io), choose the Connect
Cloud one when asked. The script prints how many files it uploads (about
160 files, under 2 MB). Publishing takes several minutes the first time while
Connect Cloud installs the packages; later updates are faster. Run the same
line again after each update to the package.

When it finishes, the app opens in your browser. Copy its URL from the
Connect Cloud page and send it to testers.

## If publishing fails

- **"All packages must be installed from a reproducible location"**: a package
  in your library was installed from a local file. Reinstall it from CRAN
  (`install.packages("name")`) or GitHub (`pak::pak("owner/name")`), then
  try again.
- **"Payload too large"**: something large was added to `R/`, `data/` or
  `inst/`; the free plan accepts bundles up to 1 GB.
- **The app starts, then stops with an error**: open the app's logs on Connect
  Cloud (the content page, then Logs) and send the last lines.

## Limits of the free plan

- The link is **public**: anyone who has it can open the app. Share it only
  with testers.
- Uploaded files are processed on Posit's servers for the tester's session and
  are not saved by the app. Testers who prefer not to upload unpublished data
  can install the package and run the same app locally.
- From November 2026 the free plan has a monthly usage-credit limit; when it
  runs out, the app stops until the next month. Check usage on the Connect
  Cloud dashboard, and archive the app when testing ends.

## Testers who use R

They can install the package from GitHub (if the repository is public, or
they have access) and run the app locally, with no upload or time limits:

```r
install.packages("pak")
pak::pak("<owner>/metaboTypeR")
metaboTypeR::launch_metaboTypeR()
```
