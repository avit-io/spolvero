{
  description = "Spolvero: the Elm architecture in a buffer of Emacs, on top of Sinopia";

  # Sinopia is the library this is written on, and the check of the subset it is written in
  # (tools/good-parts.el). Its nixpkgs is ours: one Emacs for both.
  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, the visual language of avit-io, which writes the site. As source, without evaluating
  # its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";

  outputs = { self, nixpkgs, sinopia, ocra, taccuino }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: the book (libro/), a page a chapter, as Ocra writes a folder of Org. Nothing is
      # evaluated: the answers are in the files.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "spolvero"; src = ./libro; };

      # The skills for who works here: these are of others, and ours would be in .agents/skills.
      # nix run .#skills writes them there.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = { inherit (sinopia.lib.skills) good-parts law-first refactoring; };
      };
    in
    {
      # For those who want Spolvero in their own Emacs: it joins the packages of every Emacs,
      # with Sinopia, so `emacs.pkgs.withPackages (epkgs: [ epkgs.spolvero ])` has both.
      overlays.default = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          spolvero = efinal.trivialBuild {
            pname = "spolvero";
            version = "0.1.0";
            src = ./lisp;
            packageRequires = [ efinal.sinopia ];
          };
        });
      });

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.spolvero;
        # nix build .#site → the book as a site (https://avit-io.github.io/spolvero/)
        inherit site;
        # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
        skills = skills.program;
      };

      checks.${system} = {
        inherit site;
        # The skills in the repository are those of flake.lock.
        skills = skills.check;

        # No warning is let through, the laws as tests, and the book's examples evaluated again.
        # The laws of the shell open buffers, and two examples run a command.
        lisp = pkgs.runCommand "spolvero-test-lisp"
          {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              fileset = pkgs.lib.fileset.unions [ ./lisp ./test ./libro ./tools ];
            };
            nativeBuildInputs = [ pkgs.emacs-nox ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          emacs --batch -Q -L lisp -L ${sinopia}/lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -L ${sinopia}/lisp -l ${sinopia}/tools/good-parts.el \
            $(for test in test/*-test.el; do echo "-l $test"; done) -f ert-run-tests-batch-and-exit
          touch $out
        '';

        # The package, as another flake would take it: an Emacs that has it finds it, and
        # Sinopia with it.
        package = pkgs.runCommand "spolvero-test-package"
          { nativeBuildInputs = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.spolvero ])) ]; } ''
          export HOME=$TMPDIR
          emacs --batch --eval "(progn (require 'spolvero) (princ (spolvero-app-run (spolvero-app :init (spolvero-step 0) :update (lambda (_ n) (spolvero-step (1+ n)))) '(a b))))"
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.sinopia ])) pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}
