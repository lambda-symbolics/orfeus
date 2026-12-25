{
  description = "Orfeus Common Lisp RAW processor";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    lightfast = {
      url = "github:lambda-symbolics/lightfast";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, lightfast }:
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
          lightfastBridgeName = if isDarwin then "liblightfast.dylib" else "liblightfast.so";
          guiBridgeName = if isDarwin then "liborfeus_gui_preview.dylib" else "liborfeus_gui_preview.so";
          guiLinkFlag = if isDarwin then "-dynamiclib" else "-shared";
          guiLibraryPath = pkgs.lib.makeLibraryPath ([ pkgs.lensfun pkgs.zlib pkgs.vulkan-loader pkgs.fltk_1_4 pkgs.libjpeg_turbo ] ++ darwinOnly [ pkgs.libiconv ]);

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

          lightfastNative = pkgs.stdenv.mkDerivation {
            pname = "lightfast";
            version = "unstable";
            src = lightfast;
            dontConfigure = true;
            nativeBuildInputs = [ pkgs.fltk_1_4 pkgs.gnumake ];
            buildInputs = [ pkgs.fltk_1_4 ];
            buildPhase = ''
              runHook preBuild
              make native FLTK_CONFIG=${pkgs.fltk_1_4}/bin/fltk-config CXX=${pkgs.stdenv.cc}/bin/c++
              runHook postBuild
            '';
            installPhase = ''
              runHook preInstall
              mkdir -p $out/share/lightfast $out/lib
              cp -r . $out/share/lightfast
              cp build/${lightfastBridgeName} $out/lib/
              runHook postInstall
            '';
          };

          orfeusGui = pkgs.stdenv.mkDerivation {
            pname = "orfeus-gui";
            version = "1.0.0";
            src = source;
            dontConfigure = true;
            nativeBuildInputs = [ pkgs.fltk_1_4 pkgs.gnumake ];
            buildInputs = [
              native
              lightfastNative
              pkgs.fltk_1_4
              pkgs.libjpeg_turbo
              pkgs.exiftool
              pkgs.zlib
              pkgs.vulkan-loader
            ] ++ darwinOnly [ pkgs.libiconv ];
            buildPhase = ''
              runHook preBuild
              mkdir -p native/build
              ${pkgs.stdenv.cc}/bin/c++ -std=c++17 -fPIC -O2 -Wall -Wextra \
                $(${pkgs.fltk_1_4}/bin/fltk-config --use-images --cxxflags) \
                -I${pkgs.libjpeg_turbo}/include \
                native/gui-preview.cpp -o native/build/${guiBridgeName} \
                ${guiLinkFlag} $(${pkgs.fltk_1_4}/bin/fltk-config --use-images --ldflags) \
                -L${pkgs.libjpeg_turbo}/lib -ljpeg \
                -L${lightfastNative}/share/lightfast/build -llightfast \
                -Wl,-rpath,${lightfastNative}/share/lightfast/build
              runHook postBuild
            '';
            installPhase = ''
              runHook preInstall
              mkdir -p $out/bin $out/share
              cp -r ${source} $out/share/orfeus
              chmod -R u+w $out/share/orfeus
              cp -r ${lightfastNative}/share/lightfast $out/share/lightfast
              mkdir -p $out/share/orfeus/native/build
              cp native/build/${guiBridgeName} $out/share/orfeus/native/build/
              cat > $out/bin/orfeus-gui <<'EOF'
#!${pkgs.runtimeShell}
export ORFEUS_NATIVE_LIBRARY='${native}/lib/${nativeLibraryName}'
export PATH='${pkgs.exiftool}/bin':"$PATH"
export LD_LIBRARY_PATH='${guiLibraryPath}':'@out@/share/lightfast/build':"''${LD_LIBRARY_PATH:-}"
export DYLD_LIBRARY_PATH='${guiLibraryPath}':'@out@/share/lightfast/build':"''${DYLD_LIBRARY_PATH:-}"
exec '${lisp}/bin/sbcl' --no-userinit --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "@out@/share/orfeus/orfeus.asd"))' \
  --eval '(asdf:load-asd (truename "@out@/share/lightfast/lightfast.asd"))' \
  --eval '(asdf:load-system "orfeus/gui")' \
  --eval '(orfeus/gui:main)' \
  --end-toplevel-options "$@"
EOF
              substituteInPlace $out/bin/orfeus-gui --subst-var out
              chmod +x $out/bin/orfeus-gui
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
              # Host Cargo linker settings can bind the bridge to a newer glibc
              # than the one in SBCL. Use the shell toolchain for both.
              export CARGO_TARGET_X86_64_UNKNOWN_LINUX_GNU_LINKER="${pkgs.stdenv.cc}/bin/cc"
              export RUSTFLAGS="''${RUSTFLAGS:-}"
              # Discover host Vulkan drivers via their manifests below. Adding
              # /usr/lib here also loads the host libc into Nix executables.
              export LD_LIBRARY_PATH="${pkgs.lib.makeLibraryPath [ pkgs.vulkan-loader ]}:/run/opengl-driver/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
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
              default = orfeusGui;
              orfeus-gui = orfeusGui;
              orfeus = orfeus;
              orfeus-native = native;
            };
            apps = {
              default = {
                type = "app";
                program = "${orfeusGui}/bin/orfeus-gui";
              };
              cli = {
                type = "app";
                program = "${orfeus}/bin/orfeus";
              };
              gui = {
                type = "app";
                program = "${orfeusGui}/bin/orfeus-gui";
              };
            };
            devShells.default = devShell;
        };
    in {
      packages = forAllSystems (system: (mkFor system).packages);
      apps = forAllSystems (system: (mkFor system).apps);
      devShells = forAllSystems (system: (mkFor system).devShells);
    };
}
