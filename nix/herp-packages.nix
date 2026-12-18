# herp-inc のフォークにだけあるパッケージ。本家に PR しない。
{
  lib,
  pkgs,
}: let
  inherit (pkgs.haskell.lib) compose;

  grpcHaskellSrc = pkgs.fetchFromGitHub {
    owner = "awakesecurity";
    repo = "gRPC-haskell";
    rev = "0e16723da9cb54c28b9efdb11ca5da968890c5af";
    hash = "sha256-iNaznjwRGCIpgk6kj+icygsi/z3yVI8Kjf2Uh4fmDvo=";
  };

  proto3SuiteSrc = pkgs.fetchFromGitHub {
    owner = "herp-inc";
    repo = "proto3-suite";
    rev = "b19d84fdf6fc3cf6c4508403cdaa104456bb603c";
    hash = "sha256-HXYF5sia6bO/MQYOKOh8jNeKo6WWCPqY7Y7mTyhnBs8=";
  };

  hdbcMysqlSrc = pkgs.fetchFromGitHub {
    owner = "ryantm";
    repo = "hdbc-mysql";
    rev = "80f8077b29ee27bce4141b385a8b28f42cbbbe46";
    hash = "sha256-DbiIpBNWeMbGyqYlaN/qRby4kr/IDUwRDD3isx+ctPM=";
  };

  herpLoggerSrc = pkgs.fetchFromGitHub {
    owner = "herp-inc";
    repo = "herp-logger";
    rev = "99ebe35339d973d6d47f1c307cb11da7ca42206e";
    hash = "sha256-Fm9MfhUD4HxdfJ2cCDS5gzQqIbGd/qlzq/m2eu4UnCc=";
  };

  external = f: drv: lib.pipe drv ([compose.doJailbreak compose.dontCheck] ++ f);
in {
  localPackages = {
    hs-opentelemetry-instrumentation-grpc-haskell = ../instrumentation/grpc-haskell;
    hs-opentelemetry-instrumentation-HDBC = ../instrumentation/hdbc;
    hs-opentelemetry-instrumentation-HDBC-mysql = ../instrumentation/hdbc-mysql;
    hs-opentelemetry-instrumentation-hedis = ../instrumentation/hedis;
    hs-opentelemetry-instrumentation-herp-logger-datadog = ../instrumentation/herp-logger-datadog;

    aws-s3-example = ../examples/aws-s3;
    grpc-echo-example = ../examples/grpc-echo;
    hdbc-mysql-example = ../examples/hdbc-mysql;
    herp-logger-example = ../examples/herp-logger;
    http-server = ../examples/http-server;
  };

  haskellTweaks = final: _prev: {
    grpc-haskell = external [] (final.callCabal2nix "grpc-haskell" grpcHaskellSrc {});
    grpc-haskell-core = external [] (final.callCabal2nix "grpc-haskell-core" "${grpcHaskellSrc}/core" {
      inherit (pkgs) grpc;
      gpr = pkgs.grpc;
    });
    proto3-suite = external [(compose.disableCabalFlag "large-records")] (final.callCabal2nix "proto3-suite" proto3SuiteSrc {});
    HDBC-mysql = external [(compose.appendConfigureFlag "--extra-lib-dirs=${pkgs.libmysqlclient}/lib/mariadb")] (final.callCabal2nix "HDBC-mysql" hdbcMysqlSrc {mysqlclient = pkgs.libmysqlclient;});
    herp-logger = external [] (final.callCabal2nix "herp-logger" herpLoggerSrc {});
  };
}
