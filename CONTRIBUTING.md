# Contributing to Infector

## Report a bug

Open a [bug report](https://github.com/P4suta/infector/issues/new?template=bug_report.md) with a small Cabal project or a test that reproduces the problem.
For an unexpected mutation result, include the mutant ID or source location and the status you expected.
For a security concern, follow the [private reporting instructions](SECURITY.md).

## Test a change

On Linux or macOS, activate the pinned tools from the checkout.

```sh
mise trust
mise install
eval "$(mise env -s bash)"
```

To try a change with the CLI, install it from the checkout.
With GHC 9.14.1 and cabal-install 3.16.1.0, add `--project-file=cabal.project.ghc-9.14.1` to the command.

```sh
mkdir -p "$HOME/.local/bin"
cabal install infector:exe:infector --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always
export PATH="$HOME/.local/bin:$PATH"
```

GitHub runs `mise run check:ci` on pull requests.
It checks Haskell and Cabal formatting, lints Haskell and workflows, validates the report schema, and builds both source archives.
For changes to package descriptions, project files, or dependency policy, run `mise run check:packages` and `mise run advisories` locally before pushing.
GitHub runs both checks on pull requests and merge groups that change their inputs.
GitHub also scans the pinned dependencies on `main` daily so newly published advisories surface between changes.
To run the daily scan on demand, select `advisories_only` in the `check` workflow.
Start Docker and run `mise run check` from the checkout.
The command checks the Haskell packages, verifies the Rocq proofs, and compares the extracted checker with the version that Infector ships.

Run `mise run e2e` when a change affects builds, suite execution, or report output.
For a packaging change, run `mise run test:distribution` to check both source archives outside the checkout.
Run `mise run check:local` for the full local verification before merging a release proposal.
In a pull request, link the issue and include the command and result that verify the change.

## Check package dependencies

Run `mise x -- cabal update` and `mise run deps:outdated` to compare every package in `cabal.project` and the root freeze file with Hackage.
Cabal lists newer major versions and updates to frozen packages.
The check fails when a direct dependency excludes a newer release in its current major series.
When updating the compiler or cabal-install, verify the pair with the bundled plugin and regenerate the freeze file with the selected compiler.
Keep the previous pair reproducible with its own Cabal project file and freeze file.
Run `mise run test:compatibility` to build and exercise the plugin with GHC 9.14.1, cabal-install 3.16.1.0, and `cabal.project.ghc-9.14.1.freeze`.

## Prepare a GitHub release

Release Please opens or updates one pull request for the CLI and the bundled plugin when release-worthy Conventional Commits reach `main`.
Review the proposed version and changelog, then verify the candidate using the [project's verification strategy](docs/architecture.md#verification-strategy).
Merge the release pull request when ready to reserve the version tag and create a draft GitHub release.
Run `mise run test:distribution` at the tagged revision to test installation and use of both source packages.
Build the archives from the same revision with `mise x -- cabal sdist infector infector-plugin`, attach them to the draft, and publish it once.
Use a new version tag when a published asset needs a correction.

To check the release automation's credentials, run the Release proposal workflow on `main` with `verify_only` selected.
The check requests read access and verifies that the GitHub App token covers only the Infector repository.
Credential checks use a separate queue from release updates.

## Publish the source packages

Upload the archives attached to the published GitHub release, so Hackage receives the same bytes.
Hackage accepts each version once, so upload both archives as package candidates first.

```sh
version=$(cat version.txt)
gh release download "v$version" --pattern '*.tar.gz'
mise x -- cabal upload "infector-plugin-$version.tar.gz" "infector-$version.tar.gz"
```

Check each candidate page for warnings, the description, the changelog, and the source repository links.
To preview a candidate's API reference, pass its documentation archive to `cabal upload --documentation` without `--publish`.
Publish the plugin first, because the CLI's end-to-end suite depends on it.
The second command runs after the plugin's upload succeeds.

```sh
mise x -- cabal upload --publish "infector-plugin-$version.tar.gz" &&
  mise x -- cabal upload --publish "infector-$version.tar.gz"
```

When resuming an interrupted release, open `https://hackage.haskell.org/package/infector-plugin-$version` and publish the CLI after the page exists.

Then upload both documentation archives as described in [Build the API reference](docs/README.md#build-the-api-reference).
Authenticate with a Hackage API token through `--token` or the `token` field of the Cabal configuration.
