{
  pkgs ? import <nixpkgs> { },
  src ?
    let
      # Names of top-level entries that are not inputs to the build: a file at
      # the root of the repository, or a directory there with everything under
      # it. Tools that read nix-source.json must ignore keys they do not know.
      # Read here, in the default value, so that a caller that passes src does
      # not need the file.
      inherit (pkgs.lib.importJSON ./nix-source.json) exclude;
    in
    pkgs.lib.cleanSourceWith {
      src = ./.;
      filter =
        path: type:
        pkgs.lib.cleanSourceFilter path type
        && !(dirOf path == toString ./. && builtins.elem (baseNameOf path) exclude)
        && !(
          type == "directory"
          && (
            baseNameOf path == "_build"
            || (dirOf path == toString ./. && pkgs.lib.hasPrefix "_" (baseNameOf path))
          )
        );
    },
  # Short commit hash of src, recorded in the js_of_ocaml version.
  gitRev ? null,
  addressSanitizer ? false,
  dev ? false,
  flambdaInvariants ? false,
  framePointers ? addressSanitizer,
  multidomain ? true,
  ocamltest ? true,
  pollInsertion ? multidomain,
  stackChecks ? false,
  warnError ? true,
  oxcamlClang ? false,
  oxcamlLldb ? false,
  syntaxQuotations ? false,
  withMerlin ? true,
  withAstDependentLibs ? true,
  withJsoo ? true,
  # Test-only sources for make jsoo-test, which the check phase runs.
  withJsooTestSources ? withJsoo,
}:
let
  inherit (pkgs) lib;

  # js_of_ocaml is built on top of ppxlib.
  needsPpxlibSources = withAstDependentLibs || withJsoo;

  # Select stdenv based on whether asan is enabled
  stdenv = if addressSanitizer then pkgs.clangStdenv else pkgs.stdenv;

  # Build configure flags based on features
  configureFlags =
    let
      mkFlag = bool: name: if bool then "--enable-${name}" else "--disable-${name}";
    in
    [
      "--cache-file=/dev/null"
      "--with-objcopy=${pkgs.llvm}/bin/llvm-objcopy"
      (
        if pkgs.stdenv.isDarwin then
          "--disable-assembler-suitable-for-dissector"
        else
          "--enable-assembler-suitable-for-dissector=${pkgs.llvm}/bin/llvm-mc"
      )
      (mkFlag addressSanitizer "address-sanitizer")
      (mkFlag dev "dev")
      (mkFlag flambdaInvariants "flambda-invariants")
      (mkFlag framePointers "frame-pointers")
      (mkFlag multidomain "multidomain")
      (mkFlag pollInsertion "poll-insertion")
      (mkFlag stackChecks "stack-checks")
      (mkFlag warnError "warn-error")
      (mkFlag ocamltest "ocamltest")
      (mkFlag syntaxQuotations "syntax-quotations")
    ];

  # Boot compilers
  ocaml_4_14_2 = (pkgs.ocaml-ng.ocamlPackages_4_14.ocaml.override { inherit stdenv; }).overrideAttrs {
    # This patch is from oxcaml PR 3960, which fixes an issue in the upstream
    # compiler that we use to bootstrap ourselves on ARM64
    patches = [
      ./tools/ci/local-opam/packages/ocaml-base-compiler/ocaml-base-compiler.4.14.2+oxcaml/files/ocaml-base-compiler.4.14.2+oxcaml.patch
    ];
  };

  mkBootOcaml_5_4_0 = bootStdenv: (pkgs.callPackage (
    import (pkgs.path + "/pkgs/development/compilers/ocaml/generic.nix") {
      major_version = "5";
      minor_version = "4";
      patch_version = "0";
      sha256 = "sha256-36qKLhHHmbwXZdi+9EkRQG7l9IAwJxkDgqk5+IyRImY=";
    }) {
      stdenv = bootStdenv;
    }).overrideAttrs {
      # This patch fixes an issue in the upstream compiler that we use to
      # bootstrap ourselves on ARM64
      patches = [
        ./tools/ci/local-opam/packages/ocaml-base-compiler/ocaml-base-compiler.5.4.0+oxcaml/files/ocaml-base-compiler.5.4.0+oxcaml.patch
      ];

      # This compiler only exists to bootstrap OxCaml.
      doCheck = false;
    };

  ocaml_5_4_0 = mkBootOcaml_5_4_0 stdenv;

  # CR sspies: For the time being, we use dune built with the vanilla 4.14.2 compiler.
  # Over time, we should probably define something like a "boot environment" and build
  # dune and the other dependencies with the patched system compiler.
  dune = pkgs.ocaml-ng.ocamlPackages_4_14.dune_3.overrideAttrs rec {
    # This version should be the same as in tools/ci/local-opam/packages/oxcaml-ci-deps
    version = "3.23.1";
    src = pkgs.fetchurl {
      url = "https://github.com/ocaml/dune/releases/download/${version}/dune-${version}.tbz";
      hash = "sha256-k7TnFX9rqP62HPxfhgCO/SxZA3unigF9krSr8wYyNI8=";
    };
  };

  ocamlformat = pkgs.ocaml-ng.ocamlPackages_4_14.ocamlformat.overrideAttrs (old: rec {
    name = "${old.pname}-${version}";
    version = "0.29.0";
    src = pkgs.fetchurl {
      url = "https://github.com/ocaml-ppx/ocamlformat/releases/download/${version}/ocamlformat-${version}.tbz";
      sha256 = "sha256-2sd/CpV654K7S4abB7mAOocqNPjB6uiQG0LSG2I8nbU=";
    };
  });

  # nixpkgs pins ocaml-lsp 1.25.0 for OCaml 5.4; we need at least 1.26.1.
  # ocaml-lsp 1.26 links merlin-lib 5.7, so upgrade Merlin with it: ocamlmerlin
  # and dot-merlin-reader should come from the same Merlin as ocaml-lsp.
  editorOcamlPackages = pkgs.ocaml-ng.ocamlPackages_5_4.overrideScope (
    _: osuper: {
      # ocaml-lsp 1.26 needs dune-rpc >= 3.22; nixpkgs has 3.21. The dune
      # libraries (dune-rpc, stdune, ...) take their version and src from dune,
      # and buildDunePackage builds with dune_3.
      inherit dune;
      dune_3 = dune;

      # ounit2's own test suite has a flaky threads test that can hit its
      # 600s timeout on loaded CI runners; skip upstream's tests.
      ounit2 = osuper.ounit2.overrideAttrs (_: { doCheck = false; });

      # lsp and ocaml-lsp take their version and src from jsonrpc.
      jsonrpc = osuper.jsonrpc.overrideAttrs (old: rec {
        version = "1.26.1";
        name = lib.replaceStrings [ old.version ] [ version ] old.name;
        src = pkgs.fetchurl {
          url = "https://github.com/ocaml/ocaml-lsp/releases/download/${version}/lsp-${version}.tbz";
          hash = "sha256-EPZ5JIly5WWKrUYp7WqlD4GUI1aRiqlDAchDn/4ZoN0=";
        };
      });

      # merlin-lib and dot-merlin-reader take their version and src from merlin.
      merlin = osuper.merlin.overrideAttrs (old: rec {
        version = "5.7.1-504";
        name = lib.replaceStrings [ old.version ] [ version ] old.name;
        src = pkgs.fetchurl {
          url = "https://github.com/ocaml/merlin/releases/download/v${version}/merlin-${version}.tbz";
          hash = "sha256-E5sHPPkUs4tyXFT3W4tkL2VMNJjQpLqM+oMf8CqJcNU=";
        };
      });
    }
  );

  menhirVersion = "20231231";

  menhirSrc = pkgs.fetchFromGitLab {
    domain = "gitlab.inria.fr";
    owner = "fpottier";
    repo = "menhir";
    tag = menhirVersion;
    sha256 = "sha256-veB0ORHp6jdRwCyDDAfc7a7ov8sOeHUmiELdOFf/QYk=";
  };

  menhirLib = pkgs.ocaml-ng.ocamlPackages_4_14.menhirLib.overrideAttrs (
    new: old: {
      version = menhirVersion;
      patches = [ ];
      src = menhirSrc;
    }
  );

  menhir =
    let
      menhirSdk = pkgs.ocaml-ng.ocamlPackages_4_14.menhirSdk.override { inherit menhirLib; };
    in
    (pkgs.ocaml-ng.ocamlPackages_4_14.menhir.override { inherit menhirLib; }).overrideAttrs (
      new: old: {
        patches = [ ];
        buildInputs = [
          menhirLib
          menhirSdk
        ];
        postInstall = ''
          ln -s ${menhirLib}/lib/ocaml/*/site-lib/menhirLib $out/lib/
        '';
      }
    );

  # nixpkgs does not yet provide an OCaml 5.4 package set at the pinned
  # revision, so construct one around the compiler used to bootstrap OxCaml.
  # Pin the plain pkgs.stdenv for this compiler rather than the variant
  # stdenv: a clangStdenv-built compiler records `clang` as its C compiler,
  # which isn't on PATH when the scope's packages build under the default gcc
  # stdenv (e.g. findlib's `ocamlc -custom` link of ocamlfind). Pinning also
  # keeps the dev-tool closure identical across oxcaml variants, so they share
  # cached builds.
  bootOcamlPackages =
    let
      ocaml = mkBootOcaml_5_4_0 pkgs.stdenv;
    in
    (pkgs.ocaml-ng.mkOcamlPackages ocaml).overrideScope (
      _: osuper: {
        dune_3 = dune;

        # ounit2's own test suite has a flaky threads test that can hit its
        # 600s timeout on loaded CI runners; skip upstream's tests.
        ounit2 = osuper.ounit2.overrideAttrs (_: { doCheck = false; });

        # Merlin relies on generated parser sources matching this version.
        menhirLib = osuper.menhirLib.overrideAttrs (_: {
          version = menhirVersion;
          src = menhirSrc;
        });

        # menhirGLR inherits menhirLib's pinned src, which predates the
        # menhirGLR package; menhir builds fine without it.
        menhirGLR = null;

        # nixpkgs' suggest-menhirLib patch doesn't apply to the pinned
        # menhir source (same reason the 4.14 menhir above drops it).
        menhir = osuper.menhir.overrideAttrs (_: { patches = [ ]; });
      }
    );

  mkMerlinPackages =
    testOcaml:
    let
      ocamlPackages = bootOcamlPackages.overrideScope (
        _: _: { inherit (packages) merlin-lib merlin; }
      );

      inherit (ocamlPackages) buildDunePackage;
      merlinSrc = "${src}/external/merlin";

      packages = rec {
        merlin-lib = buildDunePackage {
          pname = "merlin-lib";
          version = "dev";
          src = merlinSrc;
          duneVersion = "3";
          propagatedBuildInputs = [ ocamlPackages.csexp ];
          checkInputs = [ ocamlPackages.alcotest ];
          doCheck = true;
        };

        merlin = buildDunePackage {
          pname = "merlin";
          version = "dev";
          src = merlinSrc;
          duneVersion = "3";
          buildInputs = [
            merlin-lib
            ocamlPackages.menhirLib
            ocamlPackages.menhirSdk
            ocamlPackages.yojson
          ];
          nativeBuildInputs = [
            ocamlPackages.menhir
            pkgs.jq
          ];
          nativeCheckInputs = [
            ocamlPackages.findlib
            pkgs.python3
            pkgs.which
            testOcaml
          ];
          checkInputs = [ ocamlPackages.alcotest ];
          doCheck = true;
          checkPhase = ''
            runHook preCheck
            patchShebangs \
              tests/merlin-wrapper \
              tests/ocamlc-wrapper \
              tests/dune-wrapper \
              scripts/combine-merge-conflicts.py \
              src/ocaml-index/tests/ocamlobjinfo-wrapper
            DUNE_CACHE=disabled MERLIN_TEST_OCAML_PATH=${testOcaml} \
              dune build @check @runtest
            runHook postCheck
          '';
          meta.mainProgram = "ocamlmerlin";
          passthru = {
            devBuildInputs = [
              ocamlPackages.alcotest
              ocamlPackages.csexp
              ocamlPackages.findlib
              ocamlPackages.menhirLib
              ocamlPackages.menhirSdk
              ocamlPackages.yojson
            ];
            devNativeBuildInputs = [
              ocamlPackages.menhir
              pkgs.jq
              pkgs.python3
              pkgs.which
            ];
          };
        };
      };
    in
    packages;

  # Only the passthru dev-input lists are used here, which don't depend on the
  # testOcaml argument (it only feeds the merlin package's check phase).
  merlinDev = (mkMerlinPackages ocaml_5_4_0).merlin;

  # Dune builds the indexes that ocaml-lsp's find-references reads with
  # ocaml-index. nixpkgs doesn't package it, so build it from the source of the
  # merlin-lib that ocaml-lsp links: the reader rejects indexes written by any
  # other Merlin version. The external/merlin one won't do either, since it
  # reads OxCaml cmts and the boot build's are upstream OCaml's.
  ocamlIndex =
    let
      ocamlPackages = editorOcamlPackages;
    in
    ocamlPackages.buildDunePackage {
      pname = "ocaml-index";
      inherit (ocamlPackages.merlin-lib) version src;
      buildInputs = [ ocamlPackages.merlin-lib ];
      meta = ocamlPackages.merlin-lib.meta // {
        description = "Merlin's indexer for project-wide occurrences";
        mainProgram = "ocaml-index";
      };
    };

  # The libraries below are only there as dependencies of the shipped ones.
  # Users of the compiler package may have their own copies, at other versions,
  # so these must not be visible: each one is a wrapped library with a unique
  # name (oxcaml_private_<name>), which makes every compilation unit
  # Oxcaml_private_<name>__<Module>. Without its dune-project, it joins the
  # project that needs it (the Makefile links it into that project's
  # oxcaml-private/ directory) and installs as a sub-library of one of its
  # packages, e.g. js_of_ocaml-compiler.private.yojson. The shipped libraries
  # see the old module names through -open Oxcaml_private_<name>.
  joinConsumingProject = ''
    rm -f dune-project *.opam
  '';

  # ppx_derivers is not private: it is shipped as its own public package. It is
  # the registry through which ppxlib's Deriving and ppx_deriving see each
  # other's derivers when they are linked into the same driver, so there must
  # be a single copy of it, the one users' ppx_deriving builds on.
  ppxDeriversSrc =
    let
      version = "1.2.1";
    in
    pkgs.fetchFromGitHub {
      name = "ppx_derivers-${version}-source";
      owner = "ocaml-ppx";
      repo = "ppx_derivers";
      tag = version;
      hash = "sha256-9k4rbB1G4894F95XPMQsiVgwZKJ2XcaDUaEviArHG3s=";
    };

  # sexp_type has no releases; pin a commit. Like ppx_derivers, it is shipped
  # as its own public package: its type is part of ppxlib's interface
  # (Stdppx.Sexp.t), and must be the same as the one users' sexplib0 builds on.
  sexpTypeSrc = pkgs.applyPatches {
    name = "sexp_type-6d16004-source";
    src = pkgs.fetchFromGitHub {
      owner = "janestreet";
      repo = "sexp_type";
      rev = "6d16004ed65cbed153c130d4beba1c5655146152";
      hash = "sha256-Iq8AosBQGfl78pBr4IVRpDBMH6XDHuNvUUjeN/WgImE=";
    };
    # Only the sexp_type library is needed; sexp_type.grammar depends on
    # basement, which is not available here.
    postPatch = ''
      rm -r grammar_type
    '';
  };

  # "seq" is an empty compatibility package with no dune equivalent.
  dropSeqDependency = file: "substituteInPlace ${file} --replace-fail '(libraries seq)' ''";

  # Keep the release's opam metadata; the prepared source is read-only.
  keepReleaseOpamFiles = ''
    substituteInPlace dune-project \
      --replace-fail '(generate_opam_files true)' '(generate_opam_files false)'
  '';

  # The ppx and sedlex.utils, which only the ppx uses, are only needed while
  # building. The ppx refers to sedlex.utils as Sedlex_utils, so that name is
  # kept.
  sedlexSrc =
    let
      version = "3.7";
      libDune = pkgs.writeText "sedlex-lib-dune" ''
        (library
         (name oxcaml_private_sedlex)
         (public_name js_of_ocaml-compiler.private.sedlex)
         (libraries oxcaml_private_gen)
         (flags :standard -w +A-4-9 -safe-string -open Oxcaml_private_gen))
      '';
      commonDune = pkgs.writeText "sedlex-common-dune" ''
        (library
         (name sedlex_utils))
      '';
      syntaxDune = pkgs.writeText "sedlex-syntax-dune" ''
        (library
         (name oxcaml_private_sedlex_ppx)
         (kind ppx_rewriter)
         (libraries ppxlib oxcaml_private_sedlex sedlex_utils)
         (ppx_runtime_libraries oxcaml_private_sedlex)
         (preprocess
          (pps ppxlib.metaquot))
         (flags
          (:standard -w -9 -open Oxcaml_private_sedlex)))
      '';
    in
    pkgs.applyPatches {
      name = "sedlex-${version}-source";
      src = pkgs.fetchFromGitHub {
        owner = "ocaml-community";
        repo = "sedlex";
        tag = "v${version}";
        hash = "sha256-ucqrJkzS6cVogGUf1vU8oBpSryneMBqTjzxwsOi6Egs=";
      };
      # Adapt the ppx to the OxCaml parsetree (labeled tuples, function
      # parameters), and use the shipped unicode.ml: its promote rule
      # downloads the Unicode data.
      patches = [ ./external/patches/sedlex-oxcaml-syntax.patch ];
      postPatch = ''
        rm -r examples test src/generator
        ${joinConsumingProject}
        cp ${libDune} src/lib/dune
        cp ${commonDune} src/common/dune
        cp ${syntaxDune} src/syntax/dune
      '';
    };

  genSrc =
    let
      version = "1.1";
    in
    pkgs.applyPatches {
      name = "gen-${version}-source";
      src = pkgs.fetchFromGitHub {
        owner = "c-cube";
        repo = "gen";
        tag = "v${version}";
        hash = "sha256-ZytPPGhmt/uANaSgkgsUBOwyQ9ka5H4J+5CnJpEdrNk=";
      };
      postPatch = ''
        rm -r bench qtest
        ${joinConsumingProject}
        ${dropSeqDependency "src/dune"}
        substituteInPlace src/dune \
          --replace-fail '(name gen)' '(name oxcaml_private_gen)' \
          --replace-fail '(public_name gen)' \
            '(public_name js_of_ocaml-compiler.private.gen)' \
          --replace-fail '(wrapped false)' ""
      '';
    };

  # Cmdliner has no dune build; add one for the library.
  cmdlinerSrc =
    let
      version = "2.1.1";
      srcDune = pkgs.writeText "cmdliner-src-dune" ''
        (library
         (name oxcaml_private_cmdliner)
         (public_name js_of_ocaml-compiler.private.cmdliner))
      '';
    in
    pkgs.applyPatches {
      name = "cmdliner-${version}-source";
      src = pkgs.fetchzip {
        url = "https://erratique.ch/software/cmdliner/releases/cmdliner-${version}.tbz";
        hash = "sha256-WJEtB7PI8wB+nbVavPso4m1poy1JJnhtGQ4JRXJT2F4=";
      };
      postPatch = ''
        ${joinConsumingProject}
        cp ${srcDune} src/dune
      '';
    };

  # Only menhirLib is built from this tree; keeping the menhir executable's
  # sources out stops dune from preferring it over the one from nixpkgs.
  # Without the dune-project, the version that lib/dune reads from it is
  # spelled out.
  menhirLibrariesSrc = pkgs.applyPatches {
    name = "menhir-${menhirVersion}-libraries-source";
    src = menhirSrc;
    postPatch = ''
      find . -mindepth 1 -maxdepth 1 ! -name LICENSE ! -name lib \
        -exec rm -r {} +
      substituteInPlace lib/dune \
        --replace-fail '%{version:menhir}' '${menhirVersion}'
      substituteInPlace lib/pack/dune \
        --replace-fail '(name menhirLib)' '(name oxcaml_private_menhirlib)' \
        --replace-fail '(public_name menhirLib)' \
          '(public_name js_of_ocaml-compiler.private.menhirLib)'
    '';
  };

  yojsonSrc =
    let
      version = "2.2.2";
    in
    pkgs.applyPatches {
      name = "yojson-${version}-source";
      src = pkgs.fetchzip {
        url = "https://github.com/ocaml-community/yojson/releases/download/${version}/yojson-${version}.tbz";
        hash = "sha256-V3USV8xhN1pQq5m0KmvUwgw7MujuCdWsv3lD+8PkECA=";
      };
      postPatch = ''
        rm -r bench bin doc examples test test_json5 lib/json5
        ${joinConsumingProject}
        ${dropSeqDependency "lib/dune"}
        # Only Yojson is meant to be visible; -open Oxcaml_private_yojson would
        # otherwise put T, Basic, Safe, ... in scope in every consuming module.
        substituteInPlace lib/dune \
          --replace-fail '(name yojson)' '(name oxcaml_private_yojson)' \
          --replace-fail '(public_name yojson)' \
            '(public_name js_of_ocaml-compiler.private.yojson)' \
          --replace-fail '(modules yojson t basic safe raw common codec lexer_utils)' \
            '(modules yojson t basic safe raw common codec lexer_utils)
             (private_modules t basic safe raw common codec lexer_utils)'
        # Eta-expand to avoid exposing Buffer.add_string's OxCaml modes.
        substituteInPlace lib/write.ml \
          --replace-fail 'let write_intlit = Buffer.add_string' \
            'let write_intlit ob s = Buffer.add_string ob s' \
          --replace-fail 'let write_floatlit = Buffer.add_string' \
            'let write_floatlit ob s = Buffer.add_string ob s' \
          --replace-fail 'let write_stringlit = Buffer.add_string' \
            'let write_stringlit ob s = Buffer.add_string ob s'
      '';
    };

  outChannelRedirectSrc =
    let
      version = "0.2";
    in
    pkgs.applyPatches {
      name = "out-channel-redirect-${version}-source";
      src = pkgs.fetchzip {
        url = "https://github.com/hhugo/out-channel-redirect/releases/download/${version}/out-channel-redirect-${version}.tbz";
        hash = "sha256-ThMQaTtmT6ltL0As7K9761qEz/jPKfv3vsxnVNHeKl4=";
      };
      postPatch = keepReleaseOpamFiles;
    };

  qcheckSrc =
    let
      version = "0.25";
    in
    pkgs.applyPatches {
      name = "qcheck-${version}-source";
      src = pkgs.fetchFromGitHub {
        owner = "c-cube";
        repo = "qcheck";
        tag = "v${version}";
        hash = "sha256-Z89jJ21zm89wb9m5HthnbHdnE9iXLyaH9k8S+FAWkKQ=";
      };
      # Do not constrain the callback to Array.length's polymodal signature.
      postPatch = ''
        substituteInPlace src/core/QCheck.ml \
          --replace-fail '_opt_map_or ~d:Array.length ~f:array_sum_' \
            '_opt_map_or ~d:(fun a -> Array.length a) ~f:array_sum_'
      '';
    };

  # lrgrep explains syntax errors in ppxlib (see external/ppxlib/HACKING.jst.md).
  # Only its runtime is installed, as ppxlib.private.lrgrep_runtime: the
  # generator, and the libraries below that it needs, are only used while
  # building ppxlib.private.lrgrep. ppxlib's project lists transitive
  # dependencies explicitly.
  lrgrepSrc =
    let
      runtimeOpen = "(flags (:standard -open Oxcaml_private_lrgrep_runtime))";
      mainDune = pkgs.writeText "lrgrep-src-dune" ''
        (executable
         (name main)
         (modules main)
         (libraries cmon fix front menhirSdk mid oxcaml_private_lrgrep_runtime
           support utils valmari)
         ${runtimeOpen})
      '';
      midDune = pkgs.writeText "lrgrep-mid-dune" ''
        (library
         (name mid)
         (libraries cmon fix front lrijkstra_utils menhirSdk
           oxcaml_private_lrgrep_runtime support utils valmari)
         ${runtimeOpen})
      '';
      utilsDune = pkgs.writeText "lrgrep-utils-dune" ''
        (library
         (name utils)
         (libraries cmon fix pprint))
      '';
      supportDune = pkgs.writeText "lrgrep-support-dune" ''
        (library
         (name support)
         (wrapped false)
         (modules lrgrep_support)
         (libraries fix utils oxcaml_private_lrgrep_runtime)
         ${runtimeOpen})

        (library
         (name oxcaml_private_lrgrep_runtime)
         (public_name ppxlib.private.lrgrep_runtime)
         (modules lrgrep_runtime))
      '';
    in
    pkgs.applyPatches {
      name = "lrgrep-ba813a0-source";
      src = pkgs.fetchFromGitHub {
        owner = "let-def";
        repo = "lrgrep";
        rev = "ba813a0924297147787f7888978d344a348b6ab6";
        hash = "sha256-sf5IaQOlFVkOaG6iKTpza5nnV3HwUhVqzpLInUQvjjc=";
      };
      postPatch = ''
        find . -mindepth 1 -maxdepth 1 ! -name src ! -name support \
          -exec rm -r {} +
        cp ${mainDune} src/dune
        # Partial applications are local for OxCaml, and the printer keeps its
        # output function: eta-expand it.
        substituteInPlace src/main.ml \
          --replace-fail '(output_string oc)' '(fun s -> output_string oc s)'
        cp ${midDune} src/mid/dune
        cp ${utilsDune} src/utils/dune
        cp ${supportDune} support/dune
      '';
    };

  menhirSdkSrc = pkgs.applyPatches {
    name = "menhir-${menhirVersion}-sdk-source";
    src = menhirSrc;
    postPatch = ''
      find . -mindepth 1 -maxdepth 1 ! -name LICENSE ! -name sdk \
        -exec rm -r {} +
      substituteInPlace sdk/dune \
        --replace-fail '%{version:menhir}' '${menhirVersion}' \
        --replace-fail '(public_name menhirSdk)' ""
    '';
  };

  pprintSrc = pkgs.applyPatches {
    name = "pprint-cf300bd-source";
    src = pkgs.fetchFromGitHub {
      owner = "fpottier";
      repo = "pprint";
      rev = "cf300bd18accc35c67bd2e0f7f489973b1593643";
      hash = "sha256-RyipBcVAKRUabHCcbwI/VjyjOP42EQ6byDpXiZVaeHc=";
    };
    postPatch = ''
      find . -mindepth 1 -maxdepth 1 ! -name LICENSE ! -name src \
        -exec rm -r {} +
      substituteInPlace src/dune \
        --replace-fail '(public_name pprint)' "" \
        --replace-fail '(documentation)' ""
      # Partial applications are local for OxCaml, and a method's result must be
      # global: eta-expand the methods that wrap an output channel or a buffer.
      substituteInPlace src/PPrintEngine.ml \
        --replace-fail 'method char = output_char channel' \
          'method char c = output_char channel c' \
        --replace-fail 'method substring = output_substring channel' \
          'method substring s ofs len = output_substring channel s ofs len' \
        --replace-fail 'method char = Buffer.add_char buffer' \
          'method char c = Buffer.add_char buffer c' \
        --replace-fail 'method substring = Buffer.add_substring buffer' \
          'method substring s ofs len = Buffer.add_substring buffer s ofs len'
    '';
  };

  cmonSrc = pkgs.applyPatches {
    name = "cmon-540904d-source";
    src = pkgs.fetchFromGitHub {
      owner = "let-def";
      repo = "cmon";
      rev = "540904dde3f1dd453ba5dd113c0a8c7ac9fce7ab";
      hash = "sha256-/MwjABGNxE/wjLCZNwzvqVH0kB4ck/rHXg4FKZ4CcPI=";
    };
    postPatch = ''
      find . -mindepth 1 -maxdepth 1 ! -name LICENSE ! -name lib \
        -exec rm -r {} +
      substituteInPlace lib/dune \
        --replace-fail '(public_name cmon)' "" \
        --replace-fail 'grenier.fastdom grenier.binder_introducer' \
          'fastdom binder_introducer'
    '';
  };

  # Only cmon's dependencies, fastdom and binder_introducer, are kept.
  grenierSrc =
    let
      binderIntroducerDune = pkgs.writeText "grenier-binder_introducer-dune" ''
        (library
         (name binder_introducer)
         (modules Binder_introducer)
         (libraries fastdom)
         (wrapped false))
      '';
    in
    pkgs.applyPatches {
      name = "grenier-e09c26b-source";
      src = pkgs.fetchFromGitHub {
        owner = "let-def";
        repo = "grenier";
        rev = "e09c26b9c35a74ef14031627571ad4fadb56574a";
        hash = "sha256-JOfuXmlJiJbUnCE8f/yzCQQkgv6UFP0P5+81UlATNS4=";
      };
      postPatch = ''
        find . -mindepth 1 -maxdepth 1 ! -name LICENSE ! -name fastdom \
          ! -name binder_introducer -exec rm -r {} +
        substituteInPlace fastdom/dune \
          --replace-fail '(public_name grenier.fastdom)' ""
        rm binder_introducer/test.ml
        cp ${binderIntroducerDune} binder_introducer/dune
      '';
    };

  # Read by the oxcaml-private/* and external/ast-dependent-libs/deps/* rules
  # of the Makefile.
  ppxlibSources = {
    PPXLIB_PPX_DERIVERS_SRC = ppxDeriversSrc;
    PPXLIB_SEXP_TYPE_SRC = sexpTypeSrc;
    PPXLIB_LRGREP_SRC = lrgrepSrc;
    PPXLIB_MENHIR_SDK_SRC = menhirSdkSrc;
    PPXLIB_PPRINT_SRC = pprintSrc;
    PPXLIB_CMON_SRC = cmonSrc;
    PPXLIB_GRENIER_SRC = grenierSrc;
  };

  jsooSources = {
    SEDLEX_GEN_SRC = genSrc;
    JSOO_SEDLEX_SRC = sedlexSrc;
    JSOO_CMDLINER_SRC = cmdlinerSrc;
    JSOO_MENHIR_SRC = menhirLibrariesSrc;
    JSOO_YOJSON_SRC = yojsonSrc;
  };

  jsooTestSources = {
    JSOO_OUT_CHANNEL_REDIRECT_SRC = outChannelRedirectSrc;
    JSOO_QCHECK_SRC = qcheckSrc;
  };

  # Run make buildTarget with an installed compiler (usually OxCaml), then
  # installTarget, which installs findlib packages under $out/lib and
  # executables under $out/bin. Without an installTarget, $out is empty (for
  # checks).
  mkAstDependentLibsBuild =
    {
      pname,
      buildTarget,
      installTarget ? null,
      sources,
      extraNativeBuildInputs ? [ ],
      buildInputs ? [ ],
      postBuild ? "",
      postInstall ? "",
    }:
    compiler:
    stdenv.mkDerivation (
      {
        inherit pname;
        inherit (compiler) version meta;
        inherit src;

        nativeBuildInputs = [
          dune
          compiler
        ]
        ++ extraNativeBuildInputs;
        inherit buildInputs;

        dontConfigure = true;
        # Darwin's strip aborts on the installed .wasm runtimes.
        dontStrip = true;

        makeFlags = [
          # The Makefile's /usr/bin/env bash does not exist in the build sandbox.
          "SHELL=${stdenv.shell}"
          "REQUIRES_CONFIGURATION="
          "DUNE=${dune}/bin/dune"
          "OXCAML_INSTALL=${compiler}"
        ];

        buildFlags = [ buildTarget ];

        inherit postBuild postInstall;

        env = sources // lib.optionalAttrs (gitRev != null) { JSOO_GIT_VERSION = "ox-${gitRev}"; };
      }
      // (
        if installTarget == null then
          {
            installPhase = ''
              runHook preInstall
              mkdir "$out"
              runHook postInstall
            '';
          }
        else
          {
            installTargets = [ installTarget ];
            installFlags = [ "AST_DEPENDENT_LIBS_PREFIX=${placeholder "out"}" ];
          }
      )
    );

  jsooTools = [
    menhir
    pkgs.nodejs
    pkgs.binaryen
    pkgs.makeWrapper
  ];

  # For make jsoo-build-boot (and ppxlib-jane-build-boot): js_of_ocaml's
  # dependencies, built by the upstream boot compiler. The opam CI gets them
  # from oxcaml-ci-deps. findlib's setup hook puts the others on OCAMLPATH.
  jsooBootBuildInputs = builtins.attrValues {
    inherit (bootOcamlPackages)
      findlib
      ppxlib
      sedlex
      cmdliner
      yojson
      menhirLib
      ocaml-compiler-libs
      ;
  };

  # Builds the js_of_ocaml packages of external/js_of_ocaml with the upstream
  # boot compiler and the regular packages of their dependencies (make
  # jsoo-build-boot), as users of upstream OCaml would build them.
  jsooBootBuild = mkAstDependentLibsBuild {
    pname = "oxcaml-jsoo-boot";
    buildTarget = "jsoo-build-boot";
    sources = { };
    extraNativeBuildInputs = [ bootOcamlPackages.findlib ] ++ jsooTools;
    buildInputs = jsooBootBuildInputs;
  } bootOcamlPackages.ocaml;

  # wasm_of_ocaml runs the Binaryen tools from PATH.
  wrapWasmOfOcaml = ''
    wrapProgram "$out/bin/wasm_of_ocaml" \
      --prefix PATH : ${lib.makeBinPath [ pkgs.binaryen ]}
  '';

  mkPpxlibLibs = mkAstDependentLibsBuild {
    pname = "oxcaml-ppxlib";
    buildTarget = "ppxlib-build";
    installTarget = "ppxlib-install";
    sources = ppxlibSources;
    # For the lrgrep generator's own grammar.
    extraNativeBuildInputs = [ menhir ];
  };

  # Some generated sources of these projects are checked in and regenerated by
  # dune rules in (mode promote), which rewrite the source tree: in the build
  # sandbox that is the writable copy of the sources, so a stale checked-in
  # file goes unnoticed. Compare the vendored sources with the pristine copy
  # after building, and fail if the build changed any. The projects are the
  # ones linked into the external/ast-dependent-libs dune root; the links to
  # private dependencies that make adds to their oxcaml-private/ directories
  # are expected.
  checkPromotedSources = ''
    stale=0
    for link in external/ast-dependent-libs/*; do
      [ -L "$link" ] || continue
      project=$(realpath --relative-to=. "$link")
      diffs=$(diff -rq "$src/$project" "$project" \
        | grep -v "^Only in $project/oxcaml-private: " || true)
      if [ -n "$diffs" ]; then
        echo "$diffs" >&2
        stale=1
      fi
    done
    if [ "$stale" -ne 0 ]; then
      echo "error: the build changed checked-in files under external/;" \
        "regenerate and commit them" >&2
      exit 1
    fi
  '';

  mkJsooLibs = mkAstDependentLibsBuild {
    pname = "oxcaml-jsoo";
    buildTarget = "jsoo-build";
    installTarget = "jsoo-install";
    sources = ppxlibSources // jsooSources;
    extraNativeBuildInputs = jsooTools;
    postBuild = checkPromotedSources;
    postInstall = wrapWasmOfOcaml;
  };

  # Builds and runs small js_of_ocaml programs using only what a compiler
  # package built withJsoo ships.
  mkJsooSmokeTest =
    oxcaml:
    stdenv.mkDerivation {
      pname = "oxcaml-jsoo-smoke-test";
      inherit (oxcaml) version meta;
      src = "${src}/external/ast-dependent-libs/smoke";

      nativeBuildInputs = [
        dune
        oxcaml
        pkgs.nodejs
      ];

      dontConfigure = true;

      buildPhase = ''
        runHook preBuild
        DUNE_CACHE=disabled dune build --root . @runtest
        runHook postBuild
      '';

      installPhase = ''
        runHook preInstall
        mkdir "$out"
        runHook postInstall
      '';
    };

  # Check metadata and native consumers of the full bundled compiler install.
  mkInstalledLibrariesCheck =
    oxcaml:
    stdenv.mkDerivation {
      pname = "oxcaml-installed-libraries-check";
      inherit (oxcaml) version meta;
      inherit src;

      nativeBuildInputs = [
        bootOcamlPackages.ocaml
        bootOcamlPackages.findlib
        dune
      ];

      dontConfigure = true;
      makeFlags = [
        "SHELL=${stdenv.shell}"
        "REQUIRES_CONFIGURATION="
        "prefix=${oxcaml}"
      ];
      buildFlags = [ "check-installed-bundled" ];

      installPhase = ''
        runHook preInstall
        mkdir "$out"
        runHook postInstall
      '';
    };

  gfortran =
    # we require fortran for some bigarray tests, but adding `pkgs.gfortran`
    # directly to `nativeBuildInputs` overrides many `$PATH` entries from
    # `myStdenv` that we want to keep, such as `as` and `objcopy`
    pkgs.linkFarm "gfortran-only" { "bin/gfortran" = lib.getExe pkgs.gfortran; };

  makeLlvm =
    {
      pname,
      version,
      src,
      projects,
    }:
    pkgs.stdenv.mkDerivation {
      inherit pname version src;

      nativeBuildInputs = with pkgs; [
        cmake
        ninja
        perl
      ];

      buildInputs = with pkgs; [
        python312
        libxml2
        ncurses
        zlib
        libedit
        xz # lzma for -DLLDB_ENABLE_LZMA=ON, lldb emits a warning otherwise
        swig
      ];

      cmakeFlags = [
        "-DLLVM_ENABLE_PROJECTS=${lib.strings.concatStringsSep ";" projects}"
        "-DCMAKE_BUILD_TYPE=Release"
        "-DLLVM_TARGETS_TO_BUILD=Native"
        "-DLLDB_ENABLE_PYTHON=ON"
        "-DLLDB_ENABLE_LIBEDIT=ON"
        "-DLLDB_ENABLE_CURSES=ON"
        "-DLLDB_ENABLE_LZMA=ON"
        # Disable tests to avoid needing libc++
        "-DLLDB_INCLUDE_TESTS=OFF"
        "-DLLVM_INCLUDE_TESTS=OFF"
        "-DCLANG_INCLUDE_TESTS=OFF"
      ];

      sourceRoot = "${src.name}/llvm";
      enableParallelBuilding = true;

      # Fix permission issue: version-header-fix.py overwrites lldb-defines.h
      # during the build and needs the right permissions to do so.
      postUnpack = ''
        chmod u+w ${src.name}/lldb/include/lldb/lldb-defines.h
      '';
    }

  ;

  lldb = makeLlvm rec {
    pname = "oxcaml-lldb";
    version = "21.1.0+oxcaml0";
    projects = [
      "clang"
      "lldb"
    ];
    src = pkgs.fetchFromGitHub {
      owner = "ocaml-flambda";
      repo = "llvm-project";
      tag = "oxcaml-lldb-${version}";
      hash = "sha256-DrXQY/1MJCgSqHd4vHpUbdTVWbLZEXkDbUVRYOp3e6Y=";
    };
  };

  clang = makeLlvm {
    pname = "llvm";
    version = "oxcaml-llvmize-16.0.6-minus0";

    projects = [ "clang" ];
    src = pkgs.fetchFromGitHub {
      owner = "ocaml-flambda";
      repo = "llvm-project";
      tag = "oxcaml-llvmize-16.0.6-minus0";
      sha256 = "sha256-D3nqlXfj1CI3KaQrERRXaxYCwVDfycOpa0ryeZn8xz8=";
    };
  };
in
stdenv.mkDerivation {
  pname = "oxcaml";
  version = "5.4.0+ox";
  inherit src configureFlags;

  OXCAML_LLDB = if oxcamlLldb then "${lldb}/bin/lldb" else null;
  OXCAML_CLANG = if oxcamlClang then "${clang}/bin/clang" else null;

  enableParallelBuilding = true;
  separateDebugInfo = false;
  dontStrip = true;

  # Build js_of_ocaml and the libraries it needs along with the compiler.
  makeFlags = lib.optionals withJsoo [ "WITH_JSOO=1" ];

  # Disable _multioutConfig hook which adds --libdir=$out/lib into
  # configureFlags when separateDebugInfo is enabled, breaking OCaml's configure
  # step, which expects --libdir to be $out/lib/ocaml
  setOutputFlags = false;

  nativeBuildInputs = [
    pkgs.autoconf
    menhir
    ocaml_5_4_0
    editorOcamlPackages.ocaml-lsp
    editorOcamlPackages.merlin
    editorOcamlPackages.dot-merlin-reader
    ocamlIndex
    dune
    pkgs.pkg-config
    pkgs.rsync
    pkgs.which
    pkgs.parallel
    gfortran # Required for Bigarray Fortran tests
    ocamlformat # required for make fmt
    pkgs.removeReferencesTo
  ]
  ++ (if pkgs.stdenv.isDarwin then [ pkgs.cctools ] else [ pkgs.libtool ]) # cctools provides Apple libtool on macOS
  ++ lib.optional oxcamlLldb pkgs.python312
  ++ lib.optionals withMerlin merlinDev.devNativeBuildInputs
  ++ lib.optionals withJsoo jsooTools;

  buildInputs = [
    pkgs.llvm # llvm-objcopy is used for debuginfo
  ]
  ++ lib.optionals withMerlin merlinDev.devBuildInputs
  ++ lib.optionals withJsoo jsooBootBuildInputs;

  # The installed compiler runs its C compiler by name, and through it the
  # assembler and the linker. Naming that C compiler here makes Nix put it on
  # PATH wherever it puts this package there (nix shell, profiles, buildEnv).
  propagatedUserEnvPkgs = [ stdenv.cc ];

  # Nothing here runs libtool, so stop stdenv's configurePhase from rewriting
  # sys_lib_search_path in the checked-in build-aux/ltmain.sh.
  dontFixLibtool = true;

  preConfigure = ''
    rm -rf _build _bootinstall _install _runtest

    # We don't use autoreconfHook because libtoolize and autoheader are
    # incompatible with ocaml-flambda
    autoconf --force
  '';

  # SHELL: the Makefile's /usr/bin/env bash does not exist in the sandbox.
  doCheck = true;
  checkPhase =
    ''
      runHook preCheck
    ''
    + lib.optionalString ocamltest ''
      # See https://github.com/NixOS/nixpkgs/issues/419771.
      # The filenames in testsuite/tests/unicode get mangled by the cc and ld
      # wrappers used by nix with clang: the magic shell variables disable them.
      NIX_CC_USE_RESPONSE_FILE=0 NIX_LD_USE_RESPONSE_FILE=0 \
        make SHELL="$SHELL" ci
    ''
    + lib.optionalString withJsoo ''
      # The tests of the js_of_ocaml that the package ships, as built with it.
      make SHELL="$SHELL" jsoo-test
    ''
    + ''
      runHook postCheck
    '';

  postInstall =
    ''
      $out/bin/generate_cached_generic_functions.exe $out/lib/ocaml/cached-generic-functions
    ''
    + lib.optionalString withJsoo ''
      make SHELL="$SHELL" jsoo-install-shipped AST_DEPENDENT_LIBS_PREFIX="$out"
      ${wrapWasmOfOcaml}
    ''
    # Get rid of unused artifacts
    + ''
      rm -f $out/bin/dumpobj.byte
      rm -f $out/bin/extract_externals.byte
      rm -f $out/bin/generate_cached_generic_functions.exe
      rm -f $out/bin/ocamlcp
      rm -f $out/bin/ocamlmklib.byte
      rm -f $out/bin/ocamlmktop.byte
      rm -f $out/bin/ocamlobjinfo.byte
      rm -f $out/bin/ocamlopt.byte
      rm -f $out/bin/ocamlprof
      rm -f $out/lib/ocaml/expunge
    '';

  postFixup = ''
    remove-references-to -t ${dune} $out/lib/ocaml/Makefile.config
  '';

  shellHook =
    let
      astDependentLibsCommands =
        if needsPpxlibSources then
          "  make ppxlib-build        - Build ppxlib and its dependencies\n"
          + "  make ppxlib-install      - Install them (AST_DEPENDENT_LIBS_PREFIX=...)\n"
        else
          "  (make ppxlib-build needs this shell built with withAstDependentLibs=true)\n";
      jsooCommands =
        if withJsoo then
          "  make jsoo-build          - Build js_of_ocaml, wasm_of_ocaml and their JSIR stdlibs\n"
          + "  make jsoo-install        - Install them (AST_DEPENDENT_LIBS_PREFIX=...)\n"
          + "  make jsoo-test           - Run core JSOO compiler and JS/Wasm regressions\n"
          + "  make test-without-jsir   - Run all tests but the JSIR ones\n"
        else
          "  (make jsoo-* targets, and the JSIR tests of make test, need this shell\n"
          + "   built with withJsoo=true)\n";
      merlinCommands =
        if withMerlin then
          "  make merlin-build        - Build Merlin\n"
          + "  make merlin-test         - Run the Merlin tests\n"
          + "  make merlin-promote      - Promote Merlin test output\n"
        else
          "  (make merlin-* targets need this shell built with withMerlin=true,\n"
          + "   as the flake's devShell does)\n";
    in
    ''
      prefix="$(pwd)/_install"

      # So that builds and tests don't depend on what the calling environment
      # sets: the expected outputs of tests assume that OCAMLRUNPARAM does not
      # ask for backtraces, which some machines export by default. Export them
      # inside the shell to use them.
      unset OCAMLRUNPARAM CAMLRUNPARAM OCAMLPARAM

      cat >&2 << EOF
      OxCaml $version Development Environment
      ===============================''${version//?/=}

      Available commands:
        configurePhase           - Pre-build setup
        make boot-compiler       - Quick build (recommended for development)
        make boot-_install       - Quick install (recommended for development)
        make fmt                 - Auto-format code
        make                     - Full build
        make install             - Install
        make test                - Run all tests
        make test-one TEST=...   - Run a single test
      ${astDependentLibsCommands}${jsooCommands}${merlinCommands}EOF
    '';

  meta =
    { } // (if framePointers && !pkgs.stdenv.hostPlatform.isx86_64 then { broken = true; } else { });

  passthru = {
    inherit
      ocaml_4_14_2
      ocaml_5_4_0
      ocamlformat
      lldb
      jsooBootBuild
      mkPpxlibLibs
      mkJsooLibs
      mkJsooSmokeTest
      mkInstalledLibrariesCheck
      mkMerlinPackages
      ;
  };

  env =
    lib.optionalAttrs (withJsoo && gitRev != null) { JSOO_GIT_VERSION = "ox-${gitRev}"; }
    // lib.optionalAttrs withJsoo { OXCAML_WITH_JSIR = "true"; }
    // lib.optionalAttrs needsPpxlibSources ppxlibSources
    // lib.optionalAttrs withJsoo jsooSources
    // lib.optionalAttrs (withJsoo && withJsooTestSources) jsooTestSources;
}
