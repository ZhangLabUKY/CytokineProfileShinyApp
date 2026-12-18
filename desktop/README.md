# CytokineProfile desktop pilot

| Checkout | Installer name | Runtime |
|---|---|---|
| `devel` | CytokineProfile (Dev) | Bundled R on Windows and macOS. System R on Linux. |
| `master` | CytokineProfile | Bundled R on Windows and macOS. System R on Linux. |

The two builds use distinct app IDs so you can install and open them together. Each build uses the source in your current checkout. The optional `devel` or `master` argument selects the app identity and the in-app configuration. Switch to the intended checkout before building a branch's version.

## Build locally

Use the target operating system and architecture. On your Windows machine, open PowerShell in the repository root and use the R 4.6.1 installation already on this machine. For native dependencies you may also need the matching Rtools on Windows or the Xcode Command Line Tools on macOS. [shinyelectron requirements](https://cran.r-project.org/package=shinyelectron)

```powershell
$Rscript = Join-Path $env:LOCALAPPDATA 'Programs\R\R-4.6.1\bin\Rscript.exe'
& $Rscript --vanilla desktop/setup.R
& $Rscript --vanilla desktop/build.R --prepare-only
& $Rscript --vanilla desktop/build.R
```

`setup.R` installs and checks shinyelectron and its `renv` dependency scanner in the build machine’s R library. It also checks for Node.js 22.12+ with npm 11.5+ and installs them in the shinyelectron user cache when needed. After `Desktop build tools ready` appears, `--prepare-only` stages the launcher and `_shinyelectron.yml` for inspection, and the final command builds the installer. [shinyelectron Node.js management](https://r-pkg.thecoatlessprofessor.com/shinyelectron/articles/nodejs-management.html)

The script prints a fresh directory under `desktop-builds/` each time. Look in its `installers/` folder for the `.exe`, `.dmg`, or `.AppImage`. The generated Electron project is in `electron/electron-app/`. Set `CYTOKINEPROFILE_DESKTOP_OUTPUT` to use a shorter output path if a Windows tool hits its path-length limit.

On macOS or Linux, run the same commands as `Rscript --vanilla desktop/setup.R` and `Rscript --vanilla desktop/build.R` from the repository root. Make sure the `Rscript` on `PATH` is the one you intend to use. The packaged R version and package repositories come from `renv.lock`. The desktop build resolves packages from those repositories, so installed package versions may differ from the lockfile. [shinyelectron R dependency configuration](https://cran.r-project.org/web/packages/shinyelectron/vignettes/configuration.html#local-r-packages)

On macOS, install [XQuartz](https://www.xquartz.org/) before building so bundled R can load its X11-linked `tcltk` library. For the pilot, check launch on a Mac without XQuartz first. If startup reports a missing X11 library, install XQuartz and retry.

On Ubuntu, run `sudo apt-get update` and `sudo apt-get install -y libuv1-dev` before `desktop/setup.R` so R can compile `fs` from source. [R fs system requirements](https://cran.r-project.org/web/packages/fs/refman/fs.html)

### Run the Linux pilot

Install R for the major and minor version in `renv.lock` (currently R 4.6.x) and make sure `Rscript` is on `PATH`. Get the AppImage and `install-linux-dependencies.R` from the same release or Actions artifact, then run these commands in that download folder. Use the same R installation and user account to install dependencies and launch the app.

```bash
Rscript --vanilla install-linux-dependencies.R
chmod +x ./*.AppImage
./CytokineProfile-dev-linux-x64-0.0.2.AppImage
```

Use the filename from your download in the last command. If the AppImage reports a missing FUSE library, follow the [AppImage FUSE instructions](https://docs.appimage.org/user-guide/troubleshooting/fuse.html) for your distribution.

## Check the installers

1. Install and open the Windows and macOS builds on a test account or machine without a separate R installation. These pilot installers are built without release signing credentials, so Windows or macOS may show a security prompt. [shinyelectron code signing guide](https://cran.r-project.org/web/packages/shinyelectron/vignettes/code-signing.html)
2. Load a built-in example and import a local input file. Run a representative analysis and compare its results with the existing Shiny app. Download and open the exported ZIP. The app currently uses R’s external ZIP utility, so check for that utility if export fails on a clean machine.
3. Install both branch builds on the same machine. Confirm each opens and the `devel` build shows the development banner. Install a newer build of one branch and verify the other remains installed.

## Build and publish after a push

Once the workflow and scripts land on a branch, a push to `devel` or `master` runs the five R CMD checks and builds four desktop installers for that same commit. It publishes to [GitHub Releases](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/releases) after every check and installer build succeeds. **Run workflow** in Actions runs the checks and builds for testing. Publication runs on pushes.

| Branch | Published downloads |
|---|---|
| `devel` | The workflow refreshes the [Dev prerelease](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/releases/tag/dev-latest) at `dev-latest`. The notes record the tested commit, recent changes, and the Actions run. |
| `master` | The workflow creates a stable release tag from `Version` in `DESCRIPTION`, such as `v0.0.2`. If that version is already published, the release job skips publication. Update `Version` before pushing the next stable release. |

The installer filenames use `Version` from `DESCRIPTION`, such as `CytokineProfile-dev-windows-x64-0.0.2.exe` or `CytokineProfile-macos-arm64-0.0.2.dmg`. The Actions archives still use the workflow run number to identify each run. Find those archives under **Actions → Build CytokineProfile desktop app → your run → Artifacts**. [Downloading GitHub Actions artifacts](https://docs.github.com/en/actions/how-tos/manage-workflow-runs/download-workflow-artifacts)

If a check or installer build fails, open that same push run and choose **Re-run jobs → Re-run failed jobs**. GitHub picks up the publish job as a dependent of the failed jobs. Successful installer jobs from the earlier attempt supply their artifacts. If a newer commit already updated `dev-latest`, an older successful retry leaves that newer prerelease in place. [Re-running GitHub Actions jobs](https://docs.github.com/en/actions/how-tos/manage-workflow-runs/re-run-workflows-and-jobs)

`dev-latest` requires a mutable prerelease and permission for the workflow to move its tag. Each release includes the Linux R setup script alongside the four installers. Testers can download and install the current build from Releases. [GitHub immutable releases](https://docs.github.com/en/code-security/concepts/supply-chain-security/immutable-releases)

GitHub can require a token with write permission for Workflows when a tag points to a commit that changes workflow files relative to the default branch. For those pushes, add a repository Actions secret named `DESKTOP_RELEASE_TOKEN` with a fine-grained token scoped to this repository and read/write access to Contents and Workflows. The publish step uses the built-in Actions token when that secret is absent. [GitHub release token requirements](https://docs.github.com/en/rest/releases/releases#create-a-release)
