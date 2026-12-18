"""Publish the installers from a successful desktop workflow run."""

import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


def run(*args, check=True):
    return subprocess.run(args, check=check, capture_output=True,
                          encoding="utf-8", errors="replace")


def release_command(repo, operation, tag, *args, check=True):
    return run("gh", "release", operation, tag, "--repo", repo, *args, check=check)


def read_release(repo, tag):
    result = release_command(repo, "view", tag, "--json",
                             "assets,body,isDraft,isImmutable,isPrerelease,targetCommitish",
                             check=False)
    if result.returncode and result.stderr.strip() == "release not found":
        return None
    result.check_returncode()
    return json.loads(result.stdout)


def tag_commit(tag):
    return run("git", "rev-parse", "--verify", "--quiet", f"refs/tags/{tag}^{{commit}}",
               check=False).stdout.strip()


def set_tag(repo, tag, commit, previous):
    if previous == commit:
        return
    endpoint = f"repos/{repo}/git/refs"
    if previous:
        run("gh", "api", "--method", "PATCH", f"{endpoint}/tags/{tag}",
            "-f", f"sha={commit}", "-F", "force=true")
    else:
        run("gh", "api", "--method", "POST", endpoint,
            "-f", f"ref=refs/tags/{tag}", "-f", f"sha={commit}")


def release_files(directory, version, development):
    prefix = "CytokineProfile-dev" if development else "CytokineProfile"
    expected = {f"{prefix}-{target}-{version}.{extension}" for target, extension in (
        ("windows-x64", "exe"), ("macos-x64", "dmg"),
        ("macos-arm64", "dmg"), ("linux-x64", "AppImage"),
    )}
    expected.add("install-linux-dependencies.R")
    files = [path for path in directory.rglob("*") if path.is_file()]
    if len(files) != len(expected) or {path.name for path in files} != expected:
        raise ValueError(f"Expected these installer assets: {', '.join(sorted(expected))}")
    if any(path.stat().st_size == 0 for path in files):
        raise ValueError("An installer asset is empty.")
    return sorted(files)


def release_notes(commit, previous):
    url = f"{os.environ['GITHUB_SERVER_URL']}/{os.environ['GITHUB_REPOSITORY']}"
    run_url = f"{url}/actions/runs/{os.environ['GITHUB_RUN_ID']}"
    guide = f"{url}/blob/{commit}/desktop/README.md"
    revision = f"{previous}..{commit}" if previous and previous != commit else commit
    changes = run("git", "log", "-20", "--format=- `%h` %s", revision).stdout.strip()
    compare = f"\n\n[Full change history]({url}/compare/{previous}...{commit})" if revision != commit else ""
    return (f"Commit: [`{commit[:12]}`]({url}/commit/{commit})\n\n"
            f"[GitHub Actions run]({run_url}) · [Installation guide]({guide})\n\n"
            "On Linux, download the AppImage and `install-linux-dependencies.R`.\n\n"
            f"### Changes\n\n{changes or 'No new commits.'}{compare}")


def rename_asset(repo, asset, name, check=True):
    return run("gh", "api", "--method", "PATCH", f"repos/{repo}/releases/assets/{asset['id']}",
               "-f", f"name={name}", check=check)


def clean_old_dev_assets(repo, tag, files):
    keep = {path.name for path in files}
    for asset in read_release(repo, tag)["assets"]:
        if (asset["name"] not in keep and asset["name"].startswith(
                ("CytokineProfile-dev-", "desktop-pending-", "desktop-previous-"))):
            run("gh", "api", "--method", "DELETE", f"repos/{repo}/releases/assets/{asset['id']}")


def update_dev_release(repo, tag, files, commit, previous, notes):
    # Upload every replacement before changing any existing download name.
    pending = f"desktop-pending-{os.environ['GITHUB_RUN_ID']}-{os.environ['GITHUB_RUN_ATTEMPT']}-"
    with tempfile.TemporaryDirectory() as directory:
        staged = [Path(directory) / (pending + path.name) for path in files]
        for source, target in zip(files, staged):
            shutil.copyfile(source, target)
        release_command(repo, "upload", tag, *map(str, staged), "--clobber")

    assets = {asset["name"]: asset for asset in read_release(repo, tag)["assets"]}
    if any(assets.get(pending + path.name, {}).get("state") != "uploaded" for path in files):
        raise ValueError("The prerelease update is missing a staged asset.")

    moved = []
    tag_updated = False
    try:
        for path in files:
            old = assets.get(path.name)
            if old:
                rename_asset(repo, old, f"desktop-previous-{old['id']}-{path.name}")
                moved.append(old)
            replacement = assets[pending + path.name]
            rename_asset(repo, replacement, path.name)
            moved.append(replacement)
        set_tag(repo, tag, commit, previous)
        tag_updated = previous != commit
        release_command(repo, "edit", tag, "--notes", notes, "--prerelease", "--latest=false")
    except subprocess.CalledProcessError:
        if tag_updated:
            try:
                set_tag(repo, tag, previous, commit)
            except subprocess.CalledProcessError as error:
                print(error.stderr, file=sys.stderr)
        for asset in reversed(moved):
            result = rename_asset(repo, asset, asset["name"], check=False)
            if result.returncode:
                print(result.stderr, file=sys.stderr)
        raise


def main(directory):
    repo = os.environ["GITHUB_REPOSITORY"]
    branch = os.environ["GITHUB_REF_NAME"]
    if os.environ["GITHUB_EVENT_NAME"] != "push" or branch not in {"devel", "master"}:
        raise ValueError("Release publishing requires a push to devel or master.")
    commit = run("git", "rev-parse", "HEAD").stdout.strip()
    if commit != os.environ["GITHUB_SHA"]:
        raise ValueError("The release checkout does not match the tested commit.")
    if run("git", "merge-base", "--is-ancestor", commit, f"refs/remotes/origin/{branch}",
           check=False).returncode:
        raise ValueError(f"The tested commit is no longer on {branch}.")

    match = re.search(r"^Version:[ \t]*([0-9]+(?:[.-][0-9]+)+)[ \t]*$",
                      Path("DESCRIPTION").read_text(encoding="utf-8"), re.MULTILINE)
    if not match:
        raise ValueError("Could not read the package version from DESCRIPTION.")
    version = match[1]
    development = branch == "devel"
    tag = "dev-latest" if development else f"v{version}"
    release = read_release(repo, tag)
    previous = tag_commit(tag)

    if release and not release["isDraft"]:
        if not development:
            print(f"{tag} is already published. Change Version in DESCRIPTION for the next stable release.")
            return
        if not release["isPrerelease"] or release["isImmutable"] or not previous:
            raise ValueError("dev-latest must be a mutable prerelease with an existing tag.")
        if commit != previous and run("git", "merge-base", "--is-ancestor", commit, previous,
                                       check=False).returncode == 0:
            print(f"dev-latest already points to a newer commit than {commit}.")
            return

    existing_target = previous or (release and release["targetCommitish"])
    if not development and existing_target and existing_target != commit:
        raise ValueError(f"{tag} already targets a different commit. Use a new Version in DESCRIPTION.")

    files = release_files(directory, version, development)
    flags = ("--prerelease", "--latest=false") if development else ()
    previous_release = previous if development else run(
        "git", "describe", "--tags", "--abbrev=0", "--match", "v[0-9]*",
        "--exclude", "v*-dev*", "--exclude", tag, commit, check=False,
    ).stdout.strip()
    notes = release_notes(commit, previous_release)
    if development and release and not release["isDraft"]:
        run_url = f"/actions/runs/{os.environ['GITHUB_RUN_ID']})"
        if previous != commit or run_url not in release["body"]:
            update_dev_release(repo, tag, files, commit, previous, notes)
        clean_old_dev_assets(repo, tag, files)
    else:
        if not release:
            title = "CytokineProfile (Dev)" if development else f"CytokineProfile {version}"
            release_command(repo, "create", tag, "--draft", "--target", commit, "--title", title,
                            "--notes", notes, *flags)
        release_command(repo, "upload", tag, *map(str, files), "--clobber")
        set_tag(repo, tag, commit, previous)
        release_command(repo, "edit", tag, "--draft=false", "--verify-tag", "--notes", notes, *flags)
        if development:
            clean_old_dev_assets(repo, tag, files)
    print(f"Published {tag} from {commit}.")


if __name__ == "__main__":
    try:
        main(Path(sys.argv[1]))
    except (ValueError, subprocess.CalledProcessError) as error:
        sys.exit(error.stderr.strip() if isinstance(error, subprocess.CalledProcessError) else str(error))
