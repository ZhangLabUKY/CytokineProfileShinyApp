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
./cytokineprofile-dev-0.0.2-x86_64.AppImage
```

Use the filename from your download in the last command. If the AppImage reports a missing FUSE library, follow the [AppImage FUSE instructions](https://docs.appimage.org/user-guide/troubleshooting/fuse.html) for your distribution.

## Check the installers

1. Install and open the Windows and macOS builds on a test account or machine without a separate R installation. These pilot installers are built without release signing credentials, so Windows or macOS may show a security prompt. [shinyelectron code signing guide](https://cran.r-project.org/web/packages/shinyelectron/vignettes/code-signing.html)
2. Load a built-in example and import a local input file. Run a representative analysis and compare its results with the existing Shiny app. Download and open the exported ZIP. The app currently uses R’s external ZIP utility, so check for that utility if export fails on a clean machine.
3. Install both branch builds on the same machine. Confirm each opens and the `devel` build shows the development banner. Install a newer build of one branch and verify the other remains installed.

## Build after a push

Once the workflow and scripts are on a branch, a push to `devel` or `master` builds that commit on Windows x64, Apple Silicon and Intel macOS, and Linux x64. The same workflow also supports manual dispatch for those two branches. Open **Actions → Build CytokineProfile desktop app → your run → Artifacts** to download an archive such as `cytokineprofile-dev-windows-x64-17` or `cytokineprofile-release-macos-arm64-18`. The suffix is the workflow run number, which stays the same when a job is retried. The run page shows the exact commit. [Downloading GitHub Actions artifacts](https://docs.github.com/en/actions/how-tos/manage-workflow-runs/download-workflow-artifacts)

For branch runs, the installer version combines the base version in `DESCRIPTION` with the run number. Run 17 on `devel` would build `0.0.2-dev.17`. Run 18 on `master` would build `0.0.2-ci.18`. GitHub Releases use the version you select with a tag.

## Publish tagged installers

After testing, push a version tag to make the installers available on the repository’s [Releases page](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/releases). All four builds must succeed before publication. Choose a new tag for each release. The workflow uses that tag as the installer version. You can reuse the tested run number as the `dev.N` suffix for a prerelease. The R package version still comes from `DESCRIPTION`.

| Tag pattern | Commit to tag | GitHub download |
|---|---|---|
| `v0.0.2-dev.1` | Tested commit on `devel` | Prerelease for CytokineProfile (Dev) |
| `v0.0.2` | Tested commit on `master` | Stable release for CytokineProfile |

Commit and push the workflow and build script to `devel` before tagging it. Then tag the tested branch tip and push just that tag.

```powershell
git switch devel
git pull --ff-only origin devel
git tag -a v0.0.2-dev.1 -m "CytokineProfile desktop pilot"
git push origin refs/tags/v0.0.2-dev.1
```

After the desktop changes land on `master` and you have tested that branch, publish a stable release the same way.

```powershell
git switch master
git pull --ff-only origin master
git tag -a v0.0.2 -m "CytokineProfile desktop 0.0.2"
git push origin refs/tags/v0.0.2
```

The release includes four installers and the Linux R setup script. Releases follow the repository’s visibility and access settings. Testers download new versions from Releases and install them manually. [GitHub Releases](https://docs.github.com/en/repositories/releasing-projects-on-github/about-releases)
