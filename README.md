This is a Haskell script that transforms the resources from [ingun37/answers-db](https://github.com/ingun37/answers-db) into the static assets for the website [ingun37/answers](https://github.com/ingun37/answers). The nix build cache is pushed to the `inguncache` Cachix in the CI/CD here, and pulled from the CI/CD of the **answers** web app. Check out the github workflow files of both projects for the details.

# Build manually on macOS

```sh
brew install pkgconf icu4c openssl@3
```

Homebrew keeps OpenSSL outside the default library search path. Add the following to `cabal.project.local` in the project root, replacing the paths with the output of `brew --prefix openssl@3` plus `/include` and `/lib`. The `package hlibgit2` stanza applies these paths to the dependency that needs them:

```cabal
package hlibgit2
    extra-include-dirs: /opt/homebrew/opt/openssl@3/include
    extra-lib-dirs: /opt/homebrew/opt/openssl@3/lib
```

ICU's `icu-i18n.pc` is also outside the default `pkg-config` search path. Set `PKG_CONFIG_PATH` for the current terminal session, then build and test:

```sh
export PKG_CONFIG_PATH="$(brew --prefix icu4c)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
cabal build
cabal test
```

For Haskell Language Server in VS Code, add `haskell.serverEnvironment` to `.vscode/settings.json` (or your user settings) and reload the window. Use the absolute path printed by `brew --prefix icu4c`; VS Code settings do not run shell commands:

```json
{
  "haskell.serverEnvironment": {
    "PKG_CONFIG_PATH": "/opt/homebrew/opt/icu4c@79/lib/pkgconfig"
  }
}
```

# Data flow

```mermaid
flowchart LR
    n1["src"] --> n2(("directory-tree<br>readDirectoryWithL"))
    n3["myReader"] --> n2
    n2 --> n4["AnchoredDirTree FileType"]
    n4 --> n5(("directory-tree<br>filterDir"))
    n5 --> n8(("unfoldTree"))
    n9["myUnfolder"] --> n8
    n8 --> n10["Tree Item"]
    n11["myFilter"] --> n5
    n10 --> n12(("recurse"))
    n13["myWriter"] --> n12
    n12 --> n14["[Effect]"]

    n1@{ shape: rect}
    n9@{ shape: rect}
```

# CI/CD

## Update gitlib sha1

Check the sha1 of gitlib like this

```sh
nix-shell -p nix-prefetch-git
nix-prefetch-git https://github.com/jwiegley/gitlib.git bf256617179d853bdbc12e9283b3f570ebb9d9d7 --fetch-submodules
```

Output will look like this

```
git revision is bf256617179d853bdbc12e9283b3f570ebb9d9d7
path is /nix/store/63bx4k5nwjqwk7gv0a0k8adq796bjbpr-gitlib-bf25661
git human-readable version is -- none --
Commit date is 2025-09-04 11:17:27 -0700
hash is 13k3aymqwzpcijnjjka820nv6rkgakzbvh13glw98p1c4yhqwcbf
{
  "url": "https://github.com/jwiegley/gitlib.git",
  "rev": "bf256617179d853bdbc12e9283b3f570ebb9d9d7",
  "date": "2025-09-04T11:17:27-07:00",
  "path": "/nix/store/63bx4k5nwjqwk7gv0a0k8adq796bjbpr-gitlib-bf25661",
  "sha256": "13k3aymqwzpcijnjjka820nv6rkgakzbvh13glw98p1c4yhqwcbf",
  "hash": "sha256-bjGOoScsXJQ4fSPAvf5Ub2azLRBITSmtjOx+jqtXY44=",
  "fetchLFS": false,
  "fetchSubmodules": true,
  "deepClone": false,
  "fetchTags": false,
  "leaveDotGit": false,
  "rootDir": ""
}
```

Use the "sha256" for the `--sha256` field in the `cabal.project`.
