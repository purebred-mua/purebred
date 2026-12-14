{
  description = "Purebred development environment";

  inputs = {
    haskellNix.url = "github:ican-group/haskell.nix";
    # haskell.nix is picky about nixpkgs; let it pin a compatible one.
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    utils.url = "github:numtide/flake-utils";
    flake-compat = {
      url = "github:edolstra/flake-compat";
      flake = false;
    };

    purebred-icu = {
      url = "github:purebred-mua/purebred-icu";
      flake = false;
    };
    hs-notmuch-0-3-3 = {
      url = "https://hackage.haskell.org/package/notmuch-0.3.3/notmuch-0.3.3.tar.gz";
      flake = false;
    };
  };

  nixConfig = {
    extra-substituters = [
      "https://cache.zw3rk.com"
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
      "cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="
    ];
  };

  outputs =
    { self, nixpkgs, utils, flake-compat, haskellNix, purebred-icu, hs-notmuch-0-3-3 }:
  utils.lib.eachSystem ["x86_64-linux"] (system:
  let
    overlays = [
      haskellNix.overlay
      (final: _prev: {
        purebredProject = final.haskell-nix.cabalProject' {
          src = ./.;
          compiler-nix-name = "ghc9124";

          # Add external packages not yet represented by hackage.nix.
          cabalProjectLocal = ''
            packages:
              ${purebred-icu}
              ${hs-notmuch-0-3-3}
          '';
        };
      })
    ];

    pkgs = import nixpkgs {
      inherit system overlays;
      inherit (haskellNix) config;
    };

    project = pkgs.purebredProject;
    flake = project.flake { };

    purebred-exe = project.hsPkgs.purebred.components.exes.purebred;

    purebred-man = pkgs.runCommand "purebred-man" {
      nativeBuildInputs = [ pkgs.asciidoctor pkgs.notmuch ];
    } ''
      export HOME="$TMPDIR/home"
      export PUREBRED_CONFIG_DIR="$TMPDIR/config"
      mkdir -p "$HOME" "$PUREBRED_CONFIG_DIR" docs/man configs
      cp ${./docs/man/index.adoc} docs/man/index.adoc
      cp ${./configs/purebred.hs} configs/purebred.hs
      ${purebred-exe}/bin/purebred --dump-keybindings > docs/man/keybindings.adoc
      asciidoctor --failure-level WARN -b manpage docs/man/index.adoc
      install -Dm644 docs/man/purebred.1 "$out/share/man/man1/purebred.1"
    '';

    makePurebredWithPackages = withIcu:
    let
      ghc = project.ghcWithPackages
      (ps: [ ps.purebred ] ++ pkgs.lib.optional withIcu ps.purebred-icu);
    in
    pkgs.runCommandLocal
    "purebred-with-packages${pkgs.lib.optionalString withIcu "-icu"}"
    {
      nativeBuildInputs = [ pkgs.makeWrapper ];
      meta.mainProgram = "purebred";
    } ''
      mkdir -p $out/bin
      makeWrapper ${purebred-exe}/bin/purebred $out/bin/purebred \
      --set NIX_GHC "${ghc}/bin/ghc"
      ln -s ${purebred-man}/share $out/share
    '';

    uatRunner = pkgs.writeShellApplication {
      name = "purebred-uat";
      runtimeInputs = [
        (makePurebredWithPackages false)   # wrapped `purebred` on PATH (NIX_GHC set for dyre)
        pkgs.tmux
        pkgs.notmuch
        pkgs.elinks
      ];
      text = ''
        export TERM=''${TERM:-xterm-256color}
        exec ${project.hsPkgs.purebred.components.tests.uat}/bin/uat "$@"
      '';
    };

    mkShell = packages: project.shellFor {
      inherit packages;
      withHoogle = true;
      # These are built with the project's compiler/index-state.
      tools = {
        cabal = "latest";
        ghcid = "latest";
        hlint = "latest";
        # Keep in sync with the generator version in .github/workflows/haskell-ci.yml.
        haskell-ci = {
          src = pkgs.fetchgit {
            url = "https://github.com/haskell-CI/haskell-ci";
            rev = "355b9a90e0ecdaba31c72ddc1b0e5de7a59bb7a4";
            sha256 = "sha256-P+jDHIaIX6n3mVfvY1SzTQsLYy3eJH0Hq1f5tKfEnV8=";
          };
          version = "0.19.20250821";
        };
        haskell-language-server = "latest";
        ormolu = "latest";
      };
      buildInputs = with pkgs; [
        notmuch
        talloc
        tmux
        gnumake
        asciidoctor
        python3Packages.pygments
      ];
    };
  in
  flake // {
    legacyPackages = pkgs;
    packages = flake.packages // {
      default = self.packages.${system}.purebred-with-packages-icu;
      purebred-with-packages = makePurebredWithPackages false;
      purebred-with-packages-icu = makePurebredWithPackages true;

      purebred = pkgs.symlinkJoin {
        name = "purebred";
        paths = [ purebred-exe purebred-man ];
        meta.mainProgram = "purebred";
      };
      purebred-icu = project.hsPkgs.purebred-icu.components.library;
      purebred-email = project.hsPkgs.purebred-email.components.library;
      dyre = project.hsPkgs.dyre.components.library;
      brick = project.hsPkgs.brick.components.library;
    };
    # nix run use the wrapped binary
    apps = (flake.apps or { }) // {
      default = {
        type = "app";
        program = "${self.packages.${system}.purebred-with-packages-icu}/bin/purebred";
      };
      uat = { type = "app"; program = "${uatRunner}/bin/purebred-uat"; };
    };

    devShells = {
      default = mkShell (ps: [ ps.purebred ]);
      with-icu = mkShell (ps: [ ps.purebred ps.purebred-icu ]);
    };
  });
}
