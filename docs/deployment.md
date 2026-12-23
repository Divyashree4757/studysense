# Deployment Guide

## Local execution vs cloud deployment

| | Local (your laptop) | Cloud (Posit Connect Cloud / shinyapps.io) |
|---|---|---|
| Who can open it | Only you, at http://127.0.0.1:xxxx | Anyone with the link |
| Database | `database/app.sqlite` file on your disk, permanent | Local files are **wiped** when the app restarts or is redeployed |
| Secrets | `.Renviron` on your laptop | Entered in the hosting dashboard as environment variables |

**Important:** SQLite on free Shiny hosting is **not persistent**. If you deploy with SQLite, the app still works: it rebuilds the demo database on every start. But any users, uploads or predictions added online are lost on restart. Choose one of these:

- **Option A, demo only (simplest):** deploy with SQLite and tell examiners the online version resets. Fine for a viva demo.
- **Option B, persistent:** use a free hosted PostgreSQL database (for example Neon or Supabase) and set `DB_DRIVER=postgres`. The tables are created automatically from `database/schema_postgres.sql`.
  - Note: this code path is written but was not tested against a live PostgreSQL server during development. Test it before your demo.

---

## Step 1: Install Git
- Windows: https://git-scm.com/download/win (use the defaults). macOS: run `xcode-select --install` in Terminal.
- In RStudio, go to **Tools → Global Options → Git/SVN** and check that the Git executable is found. Restart RStudio.
- In the **RStudio Terminal** tab (not the Console), run once:
  ```bash
  git config --global user.name "Your Name"
  git config --global user.email "you@example.com"
  ```

## Step 2: Create the GitHub repository
1. Sign up at https://github.com, then click **New repository**. Name it `student-academic-performance`, set it to Public or Private, and **do not** add a README.
2. Copy the repository URL, e.g. `https://github.com/<username>/student-academic-performance.git`.

## Step 3: Lock package versions (RStudio Console)
```r
renv::init()        # creates renv.lock with the exact package versions; choose "explicit"/"implicit" if asked: implicit is fine
renv::snapshot()    # update renv.lock after installing anything new
```

## Step 4: Commit and push (RStudio Terminal)
```bash
git init
git add .
git status            # check that .Renviron and database/app.sqlite are NOT listed
git commit -m "Student Academic Performance Analysis System v1.0"
git branch -M main
git remote add origin https://github.com/<username>/student-academic-performance.git
git push -u origin main
```
GitHub asks for a login. Use a **Personal Access Token** (GitHub → Settings → Developer settings → Tokens) as the password.

## Step 5a: Deploy to Posit Connect Cloud (deploys from GitHub)
1. In the RStudio Console:
   ```r
   rsconnect::writeManifest()
   ```
   Then commit and push `manifest.json`:
   ```bash
   git add manifest.json
   git commit -m "Add manifest"
   git push
   ```
2. Go to https://connect.posit.cloud, sign in with GitHub, click **Publish → Shiny**, choose the repository, branch `main` and file `app.R`.
3. Under **Advanced settings → Variables**, add `ADMIN_PASSWORD`, `TEACHER_PASSWORD` and `STUDENT_PASSWORD` (and the `PG*` variables for Option B).
4. Click **Publish**. After each `git push`, republish (or turn on automatic publishing) to update.

## Step 5b: Or deploy to shinyapps.io (deploys from RStudio)
1. Sign up at https://www.shinyapps.io. Go to **Account → Tokens → Show → Copy to clipboard** and paste the command into the Console:
   ```r
   rsconnect::setAccountInfo(name = "...", token = "...", secret = "...")
   ```
2. Deploy without uploading your local database or secrets:
   ```r
   files <- setdiff(list.files(recursive = TRUE), c(".Renviron",
             list.files("database", pattern = "sqlite", full.names = TRUE)))
   rsconnect::deployApp(appFiles = files, appName = "studyscope")
   ```
3. Set the environment variables in the shinyapps.io dashboard under **Application → Settings → Environment Variables** (or put them in a `.Renviron` that you deploy only to the server).
4. To update later, run the same `deployApp()` command again.

## Step 6: Option B, PostgreSQL setup
1. Create a free project at Neon (https://neon.tech) or Supabase. Copy the host, database, user and password.
2. On your laptop, install the driver with `install.packages("RPostgres")`, then run `renv::snapshot()`.
3. Add the variables (`DB_DRIVER=postgres`, `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`, `PGPASSWORD`, `PGSSLMODE=require`) to your local `.Renviron`. Restart R and run the app locally to check that it connects and creates the tables.
4. Add the same variables in the hosting dashboard and redeploy.

## Step 7: Test the deployed app
Work through `docs/test_cases.md` on the public link: log in as each role, upload the sample file with errors, clean it, save it, predict, and download a PDF. Restart the app from the dashboard and check whether the data is still there. It should be with Option B, and it will be reset with Option A.

## Troubleshooting
| Problem | Fix |
|---|---|
| "An error has occurred" online | Open the hosting dashboard → **Logs**. Usually a missing package: install it locally, run `renv::snapshot()` / `writeManifest()`, and redeploy |
| Fonts look different | Google Fonts are blocked on that network; the app falls back to system fonts |
| HTML report fails online | That host has no pandoc; PDF/Excel/CSV still work |
| Login works locally but not online | The environment-variable passwords differ from the defaults. Use the ones you set |
