{
  description = "Orfeus Common Lisp RAW processor";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems f;

      mkFor = system:
        let
          pkgs = import nixpkgs { inherit system; };
          lisp = pkgs.sbcl.withPackages (packages: with packages; [
            cffi
            ironclad
          ]);
          isDarwin = pkgs.stdenv.isDarwin;
          nativeExtension = if isDarwin then "dylib" else "so";
          nativeLibraryName = "liborfeus_native.${nativeExtension}";
          darwinOnly = pkgs.lib.optionals isDarwin;

          native = pkgs.rustPlatform.buildRustPackage {
            pname = "orfeus-native";
            version = "0.1.0";
            src = pkgs.lib.cleanSource ./native;
            cargoLock.lockFile = ./native/Cargo.lock;
            nativeBuildInputs = with pkgs; [
              cmake
              nasm
              pkg-config
              shaderc
            ];
            buildInputs = with pkgs; [
              lensfun
            ] ++ darwinOnly [ libiconv ];
            doCheck = false;
            installPhase = ''
              runHook preInstall
              mkdir -p $out/lib
              library=$(find . -name '${nativeLibraryName}' -type f -print -quit)
              test -n "$library"
              install -m755 "$library" $out/lib/${nativeLibraryName}
              runHook postInstall
            '';
          };

          source = pkgs.lib.cleanSource ./.;

          orfeusWrapper = pkgs.writeShellScript "orfeus" ''
            export ORFEUS_NATIVE_LIBRARY='${native}/lib/${nativeLibraryName}'
            export PATH='${pkgs.exiftool}/bin':"$PATH"
            export LD_LIBRARY_PATH='${pkgs.lib.makeLibraryPath ([ pkgs.lensfun pkgs.zlib pkgs.vulkan-loader ] ++ darwinOnly [ pkgs.libiconv ])}':"''${LD_LIBRARY_PATH:-}"
            export DYLD_LIBRARY_PATH='${pkgs.lib.makeLibraryPath ([ pkgs.lensfun pkgs.zlib pkgs.vulkan-loader ] ++ darwinOnly [ pkgs.libiconv ])}':"''${DYLD_LIBRARY_PATH:-}"
            exec '${lisp}/bin/sbcl' --no-userinit --non-interactive \
              --eval '(require :asdf)' \
              --eval '(asdf:load-asd (truename "${source}/orfeus.asd"))' \
              --eval '(asdf:load-system "orfeus/cli")' \
              --eval '(orfeus:main)' \
              --end-toplevel-options "$@"
          '';

          orfeus = pkgs.stdenv.mkDerivation {
            pname = "orfeus";
            version = "1.0.0";
            src = source;
            dontBuild = true;
            buildInputs = [
              lisp
              native
              pkgs.exiftool
              pkgs.zlib
              pkgs.vulkan-loader
            ] ++ darwinOnly [ pkgs.libiconv ];
            installPhase = ''
              runHook preInstall
              mkdir -p $out/bin
              cp ${orfeusWrapper} $out/bin/orfeus
              runHook postInstall
            '';
          };

          devShell = pkgs.mkShell {
            packages = with pkgs; [
              lisp
              cargo
              clippy
              cmake
              exiftool
              fltk_1_4
              gnumake
              lcms2
              lensfun
              libjpeg_turbo
              libtiff
              nasm
              pkg-config
              rustc
              shaderc
              vulkan-loader
            ] ++ darwinOnly [ libiconv ];

            shellHook = ''
              export CL_SOURCE_REGISTRY="$PWD//:$PWD/../lightfast//"
              export ORFEUS_LIGHTFAST_SOURCE="$PWD/../lightfast"
              export CARGO_TARGET_DIR="$PWD/native/target-nix"
              export ORFEUS_NATIVE_LIBRARY="$CARGO_TARGET_DIR/release/${nativeLibraryName}"
            '' + pkgs.lib.optionalString isDarwin ''
              export DYLD_LIBRARY_PATH="${pkgs.lib.makeLibraryPath [ pkgs.lensfun pkgs.libiconv pkgs.vulkan-loader ]}:''${DYLD_LIBRARY_PATH:-}"
            '' + pkgs.lib.optionalString pkgs.stdenv.isLinux ''
              export LD_LIBRARY_PATH="${pkgs.lib.makeLibraryPath [ pkgs.vulkan-loader ]}:/run/opengl-driver/lib:/usr/lib:''${LD_LIBRARY_PATH:-}"
              if [ -z "''${VK_DRIVER_FILES:-}" ]; then
                # Expose every system ICD rather than the first one found: the
                # renderer ranks adapters itself and prefers an integrated GPU,
                # which measures faster than a discrete card for these
                # transfer-bound passes. Pinning one file hid the other adapters.
                orfeus_icd_files=""
                for icd_directory in /run/opengl-driver/share/vulkan/icd.d /usr/share/vulkan/icd.d /etc/vulkan/icd.d; do
                  for icd_path in "$icd_directory"/*.json; do
                    if [ -r "$icd_path" ]; then
                      case ":$orfeus_icd_files:" in
                        *":$icd_path:"*) ;;
                        *) orfeus_icd_files="''${orfeus_icd_files:+$orfeus_icd_files:}$icd_path" ;;
                      esac
                    fi
                  done
                done
                if [ -n "$orfeus_icd_files" ]; then
                  export VK_DRIVER_FILES="$orfeus_icd_files"
                fi
                unset orfeus_icd_files
              fi
            '';
          };
        in {
          packages = {
            default = orfeus;
            orfeus = orfeus;
            orfeus-native = native;
          };
          apps.default = {
            type = "app";
            program = "${orfeus}/bin/orfeus";
          };
          devShells.default = devShell;
        };
    in {
      packages = forAllSystems (system: (mkFor system).packages);
      apps = forAllSystems (system: (mkFor system).apps);
      devShells = forAllSystems (system: (mkFor system).devShells);
    };
}
