# Home manager configuration shared across all machines.

{config, pkgs, specialArgs, ...}:

let
  cloud-provider-kind = pkgs.buildGoModule {
    src = pkgs.fetchFromGitHub {
      owner = "kubernetes-sigs";
      repo = "cloud-provider-kind";
      rev = "v0.1.0";
      sha256 = "sha256-PWdw0B4RwrJfqq4tTBKGZXkt3zcxEa6p7j/0UCLhDnA=";
    };

    pname = "cloud-provider-kind";
    name = "cloud-provider-kind";

    vendorHash = null;
  };

  # # Codex moves faster than nixpkgs, so pin the release ourselves.
  # codex = pkgs.codex.overrideAttrs (_: rec {
  #   version = "0.153.3";
  #   src = pkgs.fetchFromGitHub {
  #     owner = "openai";
  #     repo = "codex";
  #     tag = "rust-v${version}";
  #     hash = "sha256-JujjJx9GHcTgirqEFr9tc4Ghzx65YNOqpNCc7rtthfI=";
  #   };
  #   cargoDeps = pkgs.rustPlatform.fetchCargoVendor {
  #     pname = "codex";
  #     inherit version src;
  #     sourceRoot = "${src.name}/codex-rs";
  #     hash = "sha256-GG6kOXmCdq+bZLU2ul0DIVL8lDuweayvZvXn6+bcUZw=";
  #   };
  # });

  # # claude-code moves faster than nixpkgs, so pin the release ourselves.
  # # Bump with `scripts/update-claude-code.sh [version]`, which rewrites
  # # claude-code.json, then `home-manager switch`.
  # claude-code =
  #   let
  #     pin = pkgs.lib.importJSON ./claude-code.json;
  #   in
  #   pkgs.claude-code.overrideAttrs (old: {
  #     inherit (pin) version;
  #     src = pkgs.fetchurl {
  #       url = "https://downloads.claude.ai/claude-code-releases/${pin.version}/darwin-arm64/claude";
  #       sha256 = pin.checksum;
  #     };
  #   });

in
{
  home.stateVersion = "22.05";
  programs.home-manager.enable = true;

  home.username = "sean";
  home.homeDirectory = "/Users/sean";

  # Use the exposed script since docker desktop will only make explicitly
  # exposed ports available.
  home.file.".bin/postgres-scratch" = {
    executable = true;
    source = ./scripts/postgres-scratch-exposed;
  };

  # Increase max number of open files per shell.
  #
  # Mac has a default of 256, and I very often hit this with emacs.
  programs.bash.bashrcExtra = ''
    ulimit -Sn 8192
    PS1='\[\033[01;31m\]$(exit_code=$?; if [ "$exit_code" -ne 0 ]; then printf "[%d] " "$exit_code"; fi)\[\033[00m\]\[\033[01;34m\]\w\[\033[00m\]\$ '
  '';
  programs.zsh.initContent = ''
    ulimit -Sn 8192
    # Keep shell shortcuts in Emacs mode even when EDITOR is nvim.
    bindkey -e
    PROMPT='%(?..%B%F{red}[%?] %f%b)%B%F{blue}%~%f%b%(#.#.$) '
  '';

  home.sessionPath = [
    "$HOME/.bin"
    "$HOME/.cargo/bin"
    "$HOME/.go/bin"
  ];

  home.sessionVariables = {
    EDITOR = "nvim";
  };

  home.file.".bin/editor" = {
    executable = true;
    source = ./scripts/editor;
  };

  home.shellAliases = {
    g = "git";
    ga = "git add";
    gap = "git add --patch";
    gb = "git branch";
    gc = "git commit";
    gd = "git diff";
    gds = "git diff --staged";
    gf = "git fetch --all --prune";
    gl = "git log --graph --decorate --oneline";
    gp = "git push";
    gpl = "git pull --ff-only";
    gs = "git status --short --branch";
    gsw = "git switch";
    gswc = "git switch --create";
    ls = "ls --color=auto";
    cdc = ''{ _cdc_dir="$(${pkgs.findutils}/bin/find "$HOME/Code" -mindepth 1 -maxdepth 3 \( -name ".*" -o -name node_modules -o -name target \) -prune -o -type d -print | fzf --layout=reverse --prompt="Code> ")"; [ -n "$_cdc_dir" ] && cd "$_cdc_dir"; unset _cdc_dir; }'';
    cdn = ''cd ~/Library/Mobile\ Documents/com~apple~CloudDocs/notes'';
    ec = "editor -nc";
    et = "editor -nw";
    nv = "nvim";
  };

  # Packages

  home.packages = with pkgs; [
    # Misc
    cacert
    cloc
    coreutils
    docker
    duckdb
    ffmpeg
    findutils
    fswatch
    fzf
    git
    gnugrep
    gnumake
    gnupg
    gnupg
    gnused
    gnutar
    htop
    imagemagick
    jq
    just
    lazygit
    neovim
    helix
    optipng
    pandoc
    qemu
    ripgrep
    tmux
    tree
    unixtools.getopt
    vim
    wget
    xz

    # Take my job
    claude-code
    codex

    # Random build bullshit
    libiconv

    # Needed for compiling psycopg2 from source since it doesn't ship a
    # wheel for mac.
    openssl
    openssl.dev

    # SQL clients
    postgresql

    # PDF rendering
    # Stuff needed for nice pdf rendering using doc-view.
    mupdf

    # Profiling
    samply

    # Linting stuff
    shellcheck

    # Link checking
    lychee

    # Cloud utilities
    (pkgs.google-cloud-sdk.withExtraComponents
      ([pkgs.google-cloud-sdk.components.gke-gcloud-auth-plugin]))
    google-cloud-sql-proxy
    awscli2

    # k8s
    kubectl
    kustomize
    kubernetes-helm
    kind
    cloud-provider-kind

    # Security
    doppler

    # C/C++
    cmake
    doxygen
    ninja

    # Protobuf
    protobuf
    protoc-gen-go
    protoc-gen-go-grpc

    # Flatbuffers
    flatbuffers

    # Thrift
    thrift

    # Rust
    rustup

    # Wasm
    wasm-pack
    wasm-bindgen-cli

    # Go
    go
    gopls
    gotools
    golangci-lint

    # Zig
    zig

    # Javascript/Typescript
    yarn
    nodejs
    typescript
    typescript-language-server
    esbuild
    bun
    pnpm

    # Java
    jdk21_headless

    # Python with some common libs.
    (python3.withPackages (ps: with ps; [
      pip
      virtualenv
      requests-cache
      requests

      # Languge server (pylsp)
      python-lsp-server
      pyls-flake8
      flake8

      # Huggingface
      huggingface-hub
    ]))
    ruff
    maturin
    pyenv
    uv

    # Fonts
    fira-mono
    ibm-plex
    inconsolata
    # iosevka
    # jetbrains-mono # Build error
    merriweather
    merriweather-sans
    open-sans
    source-code-pro
    source-sans
    source-serif
  ];

  home.file.".config/nvim" = {
    source = ./nvim;
    recursive = true;
  };

  home.file.".config/rex/init.lua".source = ./rex/init.lua;

  home.file.".emacs.d" = {
    source = ./emacs;
    recursive = true;
  };

  programs.emacs = {
    enable = true;
    package = let
      liquidGlassIcons = pkgs.fetchFromGitHub {
        owner = "jimeh";
        repo = "emacs-liquid-glass-icons";
        rev = "main";
        sha256 = "09ymkmxbr6imj6pl5wnfnwkwg8z8r4rk37r683mmbbfan2h30q6f";
      };

      # https://github.com/NixOS/nixpkgs/issues/395169
      baseEmacs = pkgs.emacs.override {
        withNativeCompilation = true;
      };

      emacsWithIcons = baseEmacs.overrideAttrs (old: {
        postInstall = (old.postInstall or "") + ''
          # For macOS 26+ - use Assets.car approach
          if [ -d $out/Applications/Emacs.app/Contents/Resources ]; then
            echo "Installing liquid glass icons..."
            cp -v ${liquidGlassIcons}/Resources/Assets.car \
               $out/Applications/Emacs.app/Contents/Resources/Assets.car

            # Update Info.plist to set CFBundleIconName using PlistBuddy
            plistFile=$out/Applications/Emacs.app/Contents/Info.plist
            /usr/libexec/PlistBuddy -c "Add :CFBundleIconName string EmacsLG1" "$plistFile" 2>/dev/null || \
            /usr/libexec/PlistBuddy -c "Set :CFBundleIconName EmacsLG1" "$plistFile"

            echo "Icon installation complete"
          fi
        '';
      });
    in (pkgs.emacsPackagesFor emacsWithIcons).withPackages (epkgs: [
      epkgs.treesit-grammars.with-all-grammars
    ]);
  };

  programs.go = {
    enable = true;
    env.GOPATH = [
      "${config.home.homeDirectory}/.go"
    ];
  };

  programs.delta = {
    enable = true;
    enableGitIntegration = true;
    options = {
      detect-dark-light = "auto";
      line-numbers = true;
      navigate = true;
      hyperlinks = true;
    };
  };

  programs.git = {
    enable = true;
    settings = {
      user = {
        email = "scsmithr@gmail.com";
        name = "Sean Smith";
      };
      core = {
        editor = "vex";
        hooksPath = "/dev/null";
      };
      github = {
        user = "scsmithr";
      };
      init = {
        defaultBranch = "main";
      };
      push = {
        autoSetupRemote = true;
      };
    };
    signing = {
      key = "BA3E3A399960AD0D";
      signByDefault = true;
    };
    attributes = [
      "*.org diff=org"
      "*.md diff=md"
    ];
    ignores = [
      "worktree/"
      "vendor/"
      "node_modules/"
      ".log/"
      ".ccls-cache/"
      ".DS_Store"
      ".envrc"
      ".direnv/"
    ];
  };

  programs.gh = {
    enable = true;
    settings = {
      git_protocol = "ssh";
      editor = "vex";
    };
  };

  programs.man = {
    enable = true;
    generateCaches = true;
  };

  # Shells

  programs.bash = {
    enable = true;
  };

  programs.zsh = {
    enable = true;
  };
}
