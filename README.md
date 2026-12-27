# purebred

[![Haskell-CI](https://github.com/purebred-mua/purebred/actions/workflows/haskell-ci.yml/badge.svg?branch=master)](https://github.com/purebred-mua/purebred/actions/workflows/haskell-ci.yml?query=branch%3Amaster)

An MUA built around [_notmuch_](https://notmuchmail.org/).

Purebred aims to pair security with ease of use. Its central design principle
is to use Haskell's type system wherever possible to enforce correctness,
catching invalid combinations at compile time rather than leaving them to fail
at runtime.

## Design

Purebred uses Haskell's type system to check configuration and extensions
before running them. Configuration is compiled through Dyre by design:
type errors are caught at compile time, and plugin types describe their hooks
and required capabilities. Explicit capability annotations let users reject
plugin upgrades that require broader access. These checks support correctness
and security, but do not guarantee freedom from runtime errors or sandbox
arbitrary Haskell code.

## Features

- Mutt-inspired, keyboard-driven terminal interface.
- Search and browse email threads using notmuch queries.
- Manage tags on messages and threads, with bulk changes and undo/redo.
- Compose messages in your preferred external editor, reply to individuals or
  groups, forward messages, and save drafts.
- Send mail through a configurable sendmail-compatible program.
- Browse and save attachments, open them with external programs, or pipe them
  to commands.
- Complete recipient addresses from Mutt alias files.
- Customise keybindings, themes, and behaviour through Haskell configuration,
  with automatic recompilation and type checking when the configuration changes.
- Extend startup configuration and outgoing message processing with plugins.
- Search within messages and view contextual keybinding help.

See the [changelog](CHANGELOG.md) for release notes and known limitations.

Press `F1` in the thread list, mail view, attachment composer, file browser or
help view to open About Purebred, showing the version, authors and release
contributors. On smaller terminals, use `Up`/`Down`, `PageUp`/`PageDown` or
`Home`/`End` to scroll through the credits.
Press `Enter`, `Esc` or `q` to close it and return to the same view.

## Requirements

- GHC >= 9.10
- notmuch
- a local mailer (e.g. `sendmail`)

## Status

This project is immature, but please join us and help. We welcome
all kinds of contributions (bug reports, testing, documentation,
code). See [HACKING](HACKING) for more info. If you want to **jump
right in**, have a look at the [easy
fix](https://github.com/purebred-mua/purebred/issues?q=is%3Aopen+is%3Aissue+label%3Aeasyfix)
issues.

![](screenshot.gif)

## Roadmap

In no particular order, planned features include:

- Plugin interface for processing mail before presentation.  This
  will enable encrypted mail (OpenPGP, S/MIME) plugins, among other
  things.

- Improved mailcap support.

- Rendering and UI improvements.


## Try it

Use the Nix flake or build from source with Cabal.

### Nix

The flake supports `x86_64-linux`, on NixOS or other Linux distributions
with Nix installed. Enable the `nix-command` and `flakes` experimental
features in your Nix configuration.

Try Purebred without cloning the repository or installing it into your profile:

```sh
$ nix run github:purebred-mua/purebred
```

Or install it into your profile:

```sh
$ nix profile install github:purebred-mua/purebred
$ purebred
```

From a cloned checkout, use `nix run .` or `nix build .` followed by
`./result/bin/purebred`.

The default package includes `purebred-icu` and wraps the executable with
a GHC environment containing the libraries needed to compile your Haskell
configuration through Dyre. You must still
[enable the plugin](#character-set-support) in your configuration.
Prefer this default over the unwrapped
`#purebred` package. You still need to configure notmuch and a local mailer.

Accept the flake's binary cache settings when prompted to use the
haskell.nix caches.

There is also a default.nix file to be used with legacy nix.

### Cabal

Install development packages for system library dependencies
first. They are needed to compile the Haskell notmuch
bindings. Note that package names vary among distributions.

- libtalloc-devel
- notmuch-devel

Make sure you have one of our supported GHC versions and
`cabal-install >= 2.4` installed.  From a cloned checkout:

```
# Update the package list needed for cabal to download dependencies
$ cabal v2-update

# Build the dependencies, library and executable
$ cabal v2-build

# Install the executable to ~/.cabal/bin
$ cabal v2-install exe:purebred

# Start Purebred in the checkout's package environment
$ cabal v2-exec -- env GHCOPTS="-package purebred" ~/.cabal/bin/purebred
```

Purebred uses [Dyre](https://hackage.haskell.org/package/dyre) to compile
`~/.config/purebred/purebred.hs` into a custom executable and run it.
Installing the executable alone is therefore not enough for custom
configuration: keep the matching GHC available, along with the `purebred`
library and any packages imported by your configuration.

The `cabal v2-exec` example above makes the checkout's build dependencies
available to GHC; `GHCOPTS` exposes the `purebred` library to the configuration
compiler. Add `-package <package-name>` for any additional packages that
need exposing. To run outside the checkout, provide an equivalent GHC
package environment containing those libraries. Rebuild your configuration
against the matching libraries when upgrading Purebred.

### Character set support

Enable [purebred-icu](https://github.com/purebred-mua/purebred-icu) for
broader character set support when decoding messages and headers.
Installing the library alone does not enable it. Add it to the plugin
list in `~/.config/purebred/purebred.hs`:

```haskell
import Purebred
import qualified Purebred.Plugin.ICU as ICU

main :: IO ()
main = purebred
  [ usePlugin ICU.plugin
  -- , other plugins
  ]
```

If you already have a configuration, keep your existing plugins and add
`usePlugin ICU.plugin` to the list. Dyre recompiles the configuration
when you next start Purebred.

The default Nix flake package already provides the library and compiler
environment. For Cabal builds, first install your distribution's ICU
development package (for example, `libicu-dev` or `libicu-devel`) and
`pkg-config`. Clone `purebred-icu` next to the Purebred checkout:

```sh
$ git clone https://github.com/purebred-mua/purebred-icu.git ../purebred-icu
```

Include both packages in `cabal.project.local`, preserving any other
project settings and package entries:

```cabal
packages: . ../purebred-icu
```

Then install the executable and expose both libraries to GHC:

```sh
$ cabal v2-install exe:purebred
$ cabal v2-install --lib purebred purebred-icu
```

Keep the matching GHC and its package environment available when running
Purebred: Dyre needs them to compile your configuration. If you use
`GHCOPTS` to control package visibility, include both `-package purebred`
and `-package purebred-icu`.


## More screenshots

![Purebred showing lazy loaded threads](docs/screenshots/1.0/index_lazy_loaded.png)

*Figure 1: Threads loaded on demand in batches of 128*


![Purebred showing the mail view](docs/screenshots/1.0/mailview.png)

*Figure 2: Browsing a thread and reading the selected message.*


![Purebred's mail composition editor](docs/screenshots/1.0/compose.png)

*Figure 3: Composing a message and managing it's attachments*


![Stay in control when opening attachments using external programs](docs/screenshots/1.0/external_viewer.png)

*Figure 4: Closing an external attachment viewer from Purebred*
