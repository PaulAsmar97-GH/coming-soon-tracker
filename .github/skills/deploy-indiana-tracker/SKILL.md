---
name: deploy-indiana-tracker
description: Use when asked to deploy, publish or release a code change to the Indiana Coming Soon Tracker on Posit Connect Cloud.
---

# Deploy the Indiana Tracker

Connect Cloud republishes the app when `main` is pushed to the GitHub repository it watches. So **a push
is a deploy**, and the app restarts.

1. `git status` and `git diff`: show the user what will be deployed. Nothing secret may be listed:
   no `.Renviron`, no `credentials.R`, nothing in `backups/`.
2. Check that the code parses: `Rscript -e "invisible(parse('app.R'))"`.
3. If a package was added or removed (`library()` or `pkg::` calls), regenerate the manifest:
   `Rscript -e "rsconnect::writeManifest(appDir = '.', appPrimaryDoc = 'app.R')"`.
4. Ask the user to run the app locally and check the change:
   `Rscript -e "shiny::runApp(launch.browser = TRUE)"`. With `.Renviron` present, the local app writes to
   the live ArcGIS layers: browse, don't click Confirm, Add or Delete unless that is the test.
5. Commit by name: `git add app.R manifest.json <other changed files>`, then
   `git commit -m "<what changed and why>"`.
6. **Ask before pushing**: "Push to main and redeploy the live Tracker now?" After a yes, run `git push`.
7. Then:
   - Open the app in Connect Cloud (Content > the app) and watch the logs until it is running.
   - Sign in. Check that the value boxes are not all zero (zero means the ArcGIS sign-in failed).
   - Check that the change is there.
8. To roll back: `git revert <commit>` and `git push`.
