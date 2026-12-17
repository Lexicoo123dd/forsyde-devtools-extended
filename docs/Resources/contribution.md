# Contribution Documentation

## Git management

All members should fork the repository and work on their local copy.
Changes should be kept on separate branches submitted as pull requests.

Add the main repository as a separate remote:

```
git remote add upstream git@github.com:sthaeron/forsyde-devtools.git
```

### Sync your fork

The local dev branch can be updated e.g. by:

```
git pull upstream dev
git push origin dev
```

### Adding a new feature

Look for a corresponding issue if there exists one.

If there is none, look through [Chaos docs](chaos.md) and
consider creating one before starting to work so other members
of the project better know what is going on.

When that's done, create a separate branch, e.g if you have added
the main repo as the `upstream` remote:

```
git checkout -b work/feature upstream/dev
# Do your work
git commit
git push origin work/feature
```

### Feature Contribution Rule

1. Separate commits for different parts of the project.
   E.g. if you contributed actor11SDF, you should separate the commits for e.g. the ForSyDeIR and the code generation.

2. Do the feature work in your own fork. You should also include at least one new test,
    see [Testing Documentation](testing.md) for more information.

3. Check that tests for other modules still complete successfully.
    If there are failing tests which are *expected* to fail as a result of your work,
    update the tests with the new expected behavior.

4. Create a pull request from the branch on the dev repo or via the link which appears when you push the new branch.

5. Wait for someone else to review, and address any resulting comments.

If there is no consensus on how to go forward it should be brought up
in the next team meeting.

Sometimes, a feature might depend on another feature or change
which needs to be handled before the pull request can be merged.

### Shared branches

If you are working together with someone, and find that e.g. meeting
in person and pair programming or sharing the screen is not enough,
you can create a shared branch on
[the main repository](https://github.com/sthaeron/forsyde-devtools).
It should be in the general form of `collab/<feature>`.

Another option is to invite the one you are collaborating with
into your own forked repository.

When the feature is ready, submit a pull request as usual.

### Commit Guideline

Each commit message should be concise, and contain commit types. More information in [conventional commits](https://www.conventionalcommits.org/en/v1.0.0/#summary). Additional messages can be placed in the body.

Typical commit types:

- fix
- feat
- build
- chore
- ci
- docs
- style
- refactor
- perf
- test

Example commit message:

```
fix: prevent racing of requests

Introduce a request id and a reference to latest request. Dismiss
incoming responses other than from latest request.
```

## Development environment

### Standard setup (Stack)

This project uses `stack` (with GHC `9.10.3`) to build and run the compiler and LSP. We recommend installing `stack` via [`ghcup`](https://www.haskell.org/ghcup/install/) or your system's package manager.

From the root of the repository:

```bash
stack build
```

You can also run the test suite with:

```bash
stack test
```

### Optional: Nix setup

If you prefer using Nix, you can install [Nix](https://nixos.org/download.html) and enter the development environment with:

```bash
nix-shell
```

### Adding Dependencies
Dependencies for the compiler that take the form of a Haskell package should be added under `build-depends:` of `common-options` in [forsyde-devtools.cabal](../../forsyde-devtools.cabal) (and `extra-deps` in [stack.yaml](../../stack.yaml) if the package is not in the configured Stackage snapshot).

If you are using the optional Nix flake, it reads [forsyde-devtools.cabal](../../forsyde-devtools.cabal) and downloads Haskell dependencies when you enter the environment with `nix develop`. Any non-Haskell build dependencies for Nix should be added under `buildInputs` in [flake.nix](../../flake.nix) (search `nixpkgs` using [search.nixos.org](https://search.nixos.org/packages)).

## Continuous Integration

There are two relevant features we are using for this project:

1. Local git hooks
2. Github actions

### Local git hooks

Copy the hooks into your local `.git/hooks` directory (if you use the optional Nix environment, this is done automatically):

```bash
cp -r ./.githooks/. ./.git/hooks
```

At this point, they are used to ensure a consistent formatting of Haskell source code.

### Github Actions

Github Actions can be specified to run e.g. new commits on main or on pull requests.
They are yaml files which live in the `.github/workflows` directory.

At this point, we only have an automatic build configured for the compiler.
In the future, we should add running the compiler on our examples and comparing the
output from the binary when executed to the simulated output from the ForSyDe model.
