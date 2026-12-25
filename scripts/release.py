#!/usr/bin/env python3
# Copyright (c) 2024 Ahmed Ali
# SPDX-License-Identifier: Apache-2.0

"""Check the committed crate, or publish it and create its GitHub release."""

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
REPO = "Ahmed-Ali/Readable-rs"
CRATE = "readable-rs"


def run(*args, cwd=ROOT, capture=False):
    result = subprocess.run(args, cwd=cwd, check=True, text=True,
                            stdout=subprocess.PIPE if capture else None)
    if capture:
        return result.stdout.strip()


def git(*args):
    return run("git", *args, capture=True)


def release_notes(source, version):
    text = (source / "CHANGELOG.md").read_text(encoding="utf-8")
    sections = re.split(r"^## ", text, flags=re.MULTILINE)[1:]
    entries = [s.partition("\n")[2].strip() for s in sections
               if s.partition("\n")[0].strip() == version]
    if len(entries) != 1 or not entries[0]:
        sys.exit(f"Expected one nonempty '## {version}' entry in CHANGELOG.md")
    return entries[0]


def preflight(version, commit):
    if git("branch", "--show-current") != "main":
        sys.exit("Publish from main.")
    remote = git("remote", "get-url", "--push", "--all", "origin")
    allowed = [prefix + REPO.lower() for prefix in
               ("https://github.com/", "git@github.com:", "ssh://git@github.com/")]
    if re.sub(r"\.git/?$|/$", "", remote.lower()) not in allowed:
        sys.exit(f"Expected origin to push to github.com/{REPO}.")
    run("gh", "auth", "status", "--hostname", "github.com")
    tag = f"refs/tags/{version}"
    if git("tag", "--list", version) and git("rev-parse", tag + "^{}") != commit:
        sys.exit(f"Local tag {version} already points to another commit.")
    refs = git("ls-remote", "--tags", remote, tag, tag + "^{}")
    tags = {name: sha for sha, name in (row.split() for row in refs.splitlines())}
    target = tags.get(tag + "^{}", tags.get(tag))
    if target and target != commit:
        sys.exit(f"GitHub tag {version} already points to another commit.")

    # The index includes yanked versions. Only resume an existing publication
    # if this commit is already tagged and the local archive matches exactly.
    index = run("curl", "-fsSL", "--max-time", "30",
                f"https://index.crates.io/re/ad/{CRATE}", capture=True)
    versions = {v["vers"]: v for v in map(json.loads, index.splitlines())}
    if not versions:
        sys.exit("Empty crates.io index response.")
    published = versions.get(version)
    if published and (published["yanked"] or not target):
        sys.exit(f"Version {version} is already reserved on crates.io.")
    return bool(target), published


def release(source, publish):
    commit = git("rev-parse", "HEAD")
    # Use only tracked files from the selected commit, including in the dry run.
    run("git", "clone", "--quiet", "--no-local", "--no-checkout", "--depth=1",
        "--no-tags", ROOT, source)
    run("git", "checkout", "--quiet", "--detach", commit, cwd=source)
    metadata = json.loads(run("cargo", "metadata", "--locked", "--no-deps",
                              "--format-version=1", cwd=source, capture=True))
    package, = metadata["packages"]
    version = package["version"]
    if package["name"] != CRATE or not re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", version):
        sys.exit("Expected a stable readable-rs version in Cargo.toml.")
    notes = release_notes(source, version)
    title = f"{CRATE} {version}"
    print(f"{title} at {commit}\n\n{notes}\n", flush=True)
    tagged, published = preflight(version, commit) if publish else (False, None)

    run("cargo", "fmt", "--check", cwd=source)
    run("cargo", "clippy", "--locked", "--all-targets", "--", "-D", "warnings", cwd=source)
    run("cargo", "test", "--locked", cwd=source)
    os.environ["RUSTDOCFLAGS"] = "-D warnings"
    run("cargo", "doc", "--locked", "--no-deps", cwd=source)
    upload = ["cargo", "publish", "--locked", "--registry", "crates-io"]
    if published:
        run("cargo", "package", "--locked", cwd=source)
        archive = Path(metadata["target_directory"]) / "package" / f"{CRATE}-{version}.crate"
        if hashlib.sha256(archive.read_bytes()).hexdigest() != published["cksum"]:
            sys.exit("The published archive differs from this checkout. Stopping.")
        print("Verified existing crates.io archive. Skipping upload.")
    else:
        run(*upload, "--dry-run", cwd=source)
    if not publish:
        print(f"Dry run passed. Use --publish to push main and tag {version}, "
              "publish to crates.io and create the GitHub release.")
        return

    if git("rev-parse", "HEAD") != commit or git("branch", "--show-current") != "main":
        sys.exit("HEAD changed during checks. Run the release again.")
    if not tagged:
        if not git("tag", "--list", version):
            run("git", "tag", "-a", version, commit, "-m", title)
        run("git", "push", "--atomic", "origin", f"{commit}:refs/heads/main",
            f"refs/tags/{version}")
    if not published:
        run(*upload, cwd=source)
    run("gh", "release", "create", version, "--repo", f"github.com/{REPO}",
        "--verify-tag", "--title", title, "--notes", notes)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--dry-run", action="store_true", help="check committed HEAD only (default)")
    mode.add_argument("--publish", action="store_true",
                      help="push main and its tag, publish to crates.io and create a GitHub release")
    args = parser.parse_args()
    try:
        with tempfile.TemporaryDirectory(prefix="readable-release-") as temp:
            release(Path(temp) / "source", args.publish)
    except subprocess.CalledProcessError as error:
        sys.exit(f"{error.cmd[0]} failed (exit {error.returncode}).")
    except (OSError, ValueError) as error:
        sys.exit(str(error))
