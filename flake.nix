{
  description = "A simple nostr library, client and relay";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = {
    self,
    nixpkgs,
    flake-utils,
  }:
    flake-utils.lib.eachDefaultSystem (system: let
      pkgs = import nixpkgs { inherit system; config.allowUnfree = true; };
      code-coverage-report = pkgs.callPackage ./Contrib/coverage.nix {};
      git-hooks = pkgs.callPackage ./Contrib/trailing-spaces.nix {};
    in {
      packages = {
        default = self.packages.${system}.nostra;

        nostra = pkgs.callPackage ./Contrib/default.nix {
          dotnet-sdk = pkgs.dotnet-sdk_10;
          dotnet-runtime = pkgs.dotnet-runtime_10;
          gitRev = self.shortRev or "dirty";
        };
      };

      devShells = with pkgs; {
        default = mkShell {
          name = "nostra-shell";
          packages = [
            dotnet-sdk_10
            nuget-to-json
            sqlite-interactive
            websocat
            git-hooks
            code-coverage-report
            zlib # Aot
            jetbrains.rider
            claude-code
            # Plays videos in the desktop app (LibVLCSharp loads it)
            libvlc
            # Avalonia GUI dependencies
            fontconfig
            freetype
            libGL
            xorg.libX11
            xorg.libXcursor
            xorg.libXi
            xorg.libXrandr
            xorg.libXext
            xorg.libXrender
            xorg.libXinerama
          ];

          DOTNET_ROOT = "${dotnet-sdk_10}";
          DOTNET_CLI_TELEMETRY_OPTOUT = "1";
          DOTNET_NOLOGO = "1";

          LD_LIBRARY_PATH = lib.makeLibraryPath [
            libvlc
            fontconfig
            freetype
            libGL
            xorg.libX11
            xorg.libXcursor
            xorg.libXi
            xorg.libXrandr
            xorg.libXext
            xorg.libXrender
            xorg.libXinerama
          ];

          shellHook = ''
            export GIT_TOP_LEVEL="$(${pkgs.git}/bin/git rev-parse --show-toplevel)"
            ln -f -s ${git-hooks}/bin/pre-commit $GIT_TOP_LEVEL/.git/hooks/pre-commit
            export PS1='\n\[\033[1;34m\][Nostra:\w]\$\[\033[0m\] '
          '';
        };
      };
    });
}
