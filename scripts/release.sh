#!/usr/bin/env bash
# Copyright (c) 2024 Ahmed Ali
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

die() { echo "$*" >&2; exit 1; }
usage="Usage: $0 [--dry-run | --publish]"
[[ $# -le 1 ]] || die "$usage"
case ${1:---dry-run} in
    --dry-run) publish=false ;;
    --publish) publish=true ;;
    -h|--help)
        echo "$usage"
        echo "The default checks committed HEAD. --publish pushes main and the tag, uploads the crate and creates a GitHub release."
        exit 0 ;;
    *) die "$usage" ;;
esac

cd "$(dirname "$0")/.."
root=$PWD
repo=Ahmed-Ali/Readable-rs
commit=$(git rev-parse HEAD)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/readable-release.XXXXXXXX")
trap 'rm -rf -- "$tmp"' EXIT

# Build only the selected commit, even when the working tree has local edits.
git clone -q --no-local --depth=1 --no-tags --no-checkout "$root" "$tmp/source"
git -C "$tmp/source" checkout -q --detach "$commit"
pkg=$(cd "$tmp/source" && cargo pkgid --locked -p readable-rs)
version=${pkg##*[@#]}
[[ $version =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || die "Expected a stable readable-rs version."
tag="refs/tags/$version"
title="readable-rs $version"
awk -v heading="## $version" '
    /^## / { active = ($0 == heading); matches += active; next }
    active { print; if (NF) content = 1 }
    END { if (matches != 1 || !content) exit 1 }
' "$tmp/source/CHANGELOG.md" > "$tmp/notes" || die "Expected one nonempty '## $version' entry in CHANGELOG.md."
echo "$title at $commit"
cat "$tmp/notes"

target=
checksum=
if $publish; then
    [[ $(git branch --show-current) == main ]] || die "Publish from main."
    remote=$(git remote get-url --push --all origin)
    shopt -s nocasematch
    [[ $remote =~ ^(https://github\.com/|git@github\.com:|ssh://git@github\.com/)$repo(\.git)?/?$ ]] ||
        die "Expected origin to push to github.com/$repo."
    shopt -u nocasematch
    gh auth status --hostname github.com
    refs=$(git ls-remote --tags "$remote" "$tag" "$tag^{}")
    # Annotated tags have a second, peeled entry pointing at the commit.
    target=$(awk -v t="$tag" '$2==t {id=$1} $2==t "^{}" {peeled=$1} END {print peeled ? peeled : id}' <<< "$refs")
    [[ -z $target || $target == "$commit" ]] || die "GitHub tag $version points to another commit."
    if git show-ref --verify --quiet "$tag"; then
        [[ $(git rev-parse "$tag^{}") == "$commit" ]] || die "Local tag $version points to another commit."
    fi

    # A yanked version still occupies its slot in the registry.
    checksum=$(curl -fsSL --max-time 30 https://index.crates.io/re/ad/readable-rs |
        jq -ser --arg v "$version" '
            if length == 0 then error("Empty crates.io index") else . end |
            map(select(.vers == $v)) |
            if length == 0 then ""
            elif .[0].yanked then error("Version \($v) was yanked")
            else .[0].cksum end')
    [[ -z $checksum || -n $target ]] || die "Version $version already exists without a matching GitHub tag."
fi

cd "$tmp/source"
cargo fmt --check
cargo clippy --locked --all-targets -- -D warnings
cargo test --locked
RUSTDOCFLAGS="-D warnings" cargo doc --locked --no-deps
if [[ -n $checksum ]]; then
    # Resume after an upload only if this commit produces the identical crate.
    cargo package --locked --target-dir "$tmp/build"
    archive="$tmp/build/package/readable-rs-$version.crate"
    if command -v sha256sum >/dev/null; then
        digest=$(sha256sum "$archive")
    else
        digest=$(shasum -a 256 "$archive")
    fi
    [[ ${digest%% *} == "$checksum" ]] || die "Published archive differs from this checkout."
else
    cargo publish --locked --registry crates-io --dry-run
fi
if ! $publish; then
    echo "Dry run passed. Use --publish to push main and tag $version, publish to crates.io and create the GitHub release."
    exit 0
fi

cd "$root"
[[ $(git rev-parse HEAD) == "$commit" && $(git branch --show-current) == main ]] ||
    die "HEAD changed during checks. Run the release again."
if [[ -z $target ]]; then
    if ! git show-ref --verify --quiet "$tag"; then
        git tag -a "$version" "$commit" -m "$title"
    fi
    [[ $(git rev-parse "$tag^{}") == "$commit" ]] || die "Tag changed during checks."
    git push --atomic origin "$commit:refs/heads/main" "$tag"
fi
if [[ -z $checksum ]]; then
    (cd "$tmp/source" && cargo publish --locked --registry crates-io)
fi
gh release create "$version" --repo "github.com/$repo" --verify-tag --title "$title" --notes-file "$tmp/notes"
