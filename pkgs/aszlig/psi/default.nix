{ lib, stdenv, fetchFromGitHub, cmake, pkg-config, cyrus_sasl
, hunspell, libomemo-c, libxscrnsaver, protobufc, qt6

, replaceVarsWith

, jid ? "something@example.org"
, resource ? "psi-aszlig"
}:

let
  qdarkstyle = fetchFromGitHub {
    owner = "ColinDuquesnoy";
    repo = "QDarkStyleSheet";
    rev = "6f3962e63749893f951be73ebfec93e83fffebf2";
    hash = "sha256-fPyavFjsyffFKgQzJYFHLUMcz44zv87P/WeBGHzlNew";
  };

  usrsctp = stdenv.mkDerivation {
    pname = "usrsctp";
    version = "git20261007";

    src = fetchFromGitHub {
      owner = "sctplab";
      repo = "usrsctp";
      rev = "c625e21950600460cb5c6075616eb1622df2b06a";
      hash = "sha256-DvnQecl9QH1Je0kPofplf5t2Uuc2MapLTEcsSjzN28k";
    };

    nativeBuildInputs = [ cmake ];
  };

  jdns = stdenv.mkDerivation (finalAttrs: {
    pname = "jdns";
    version = "3.1.4";

    src = fetchFromGitHub {
      owner = "psi-im";
      repo = "jdns";
      tag = "v${finalAttrs.version}";
      hash = "sha256-6NYbLVzOuctZ75mYMU0xUFp5+Y40ma40+VqwSTvpu9g";
    };

    cmakeFlags = [
      "-DBIN_INSTALL_DIR=${placeholder "out"}/bin"
      "-DINCLUDE_INSTALL_DIR=${placeholder "out"}/include"
    ];
    nativeBuildInputs = [ cmake ];
    buildInputs = [ qt6.qtbase ];
    dontWrapQtApps = true;
  });

  qca3 = stdenv.mkDerivation (finalAttrs: {
    pname = "qca";
    version = "3.5.3";

    src = fetchFromGitHub {
      owner = "psi-im";
      repo = "qca";
      tag = "v${finalAttrs.version}";
      hash = "sha256-5CGMfm+cy6Wu/VyzL7fY93udVByCQeVtCCxPfIV6RyE";
    };

    nativeBuildInputs = [ cmake ];
    buildInputs = [ qt6.qtbase cyrus_sasl ];
    cmakeFlags = [ "-Dqca_CERTSTORE=/etc/ssl/certs/ca-certificates.crt" ];
    dontWrapQtApps = true;
  });

in stdenv.mkDerivation (finalAttrs: {
  pname = "psi";
  version = "2.0git20261222aszlig";

  src = fetchFromGitHub {
    owner = "psi-im";
    repo = "psi";
    rev = "6bcdb9522e50b3415dd1c4d5a5e88f11caf6858e";
    hash = "sha256-Kxht3csmnQOgwKQMV6xEMkXZFsCtJWDGlXy+IQeDFJk";
    fetchSubmodules = true;
  };

  plugins = fetchFromGitHub {
    owner = "psi-im";
    repo = "plugins";
    rev = "313d762571f8a1b23a0581039593858711d4a6cd";
    hash = "sha256-ywvriLHBx7GCIjQ+mC4mezcsv086glDnb2v2nv1HIW0";
  };

  patches = [
    ./darkstyle.patch
    ./keep-urgency-hint.patch
    (replaceVarsWith {
      name = "config.patch";
      src = ./config.patch.in;
      replacements = {
        inherit jid resource;
      };
    })
  ];

  preConfigure = ''
    cp --no-preserve=all -rt plugins "$plugins"/*
  '';

  cmakeFlags = [
    "-DENABLE_PLUGINS=ON" "-DUSE_KEYCHAIN=OFF"
    "-DPSI_VERSION=${finalAttrs.version}"
    "-DUSE_QT6=ON" "-DQDARKSTYLE_PATH=${qdarkstyle}"
  ];

  nativeBuildInputs = [ cmake pkg-config qt6.wrapQtAppsHook ];
  buildInputs = [
    hunspell jdns libomemo-c libxscrnsaver protobufc qca3 usrsctp
    qt6.qtbase qt6.qtmultimedia
  ];
})
