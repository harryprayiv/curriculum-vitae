{
  description = "curriculum-vitae: a resume and CV builder that resolves documents from a tagged library";

  inputs = {
    # Haskell
    haskellNix.url = "github:input-output-hk/haskell.nix";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    hackage = {
      url = "github:input-output-hk/hackage.nix";
      flake = false;
    };
    haskellNix.inputs.hackage.follows = "hackage";

    # PureScript
    purs-nix.url = "github:purs-nix/purs-nix";
    ps-tools.follows = "purs-nix/ps-tools";

    # PureScript packages that are not in the purs-nix package set. Same
    # pins as cheeblr.
    purescript-hyrule = {
      url = "github:mikesol/purescript-hyrule/a2a32e02a0d8518d906ec5fb3192261f63667338";
      flake = false;
    };
    purescript-deku = {
      url = "github:mikesol/purescript-deku/276f48adde3d9354f61917f7e9ae2ae7b43df6b2";
      flake = false;
    };
    purescript-deku-css = {
      url = "github:mikesol/purescript-deku/06a06a2908b2a400a0ab9224c8128aa5988e674d";
      flake = false;
    };

    # Hylograph draws the two pictures on the Why page. Pinned to the
    # versions in registry package set 77.4.0, the set frontend/spago.yaml
    # names. Pure PureScript with small foreign modules; no npm packages.
    purescript-hylograph-graph = {
      url = "github:afcondon/purescript-hylograph-graph/4b359acca62491ada8eaff013f676997b5ecd608";
      flake = false;
    };
    purescript-hylograph-transitions = {
      url = "github:afcondon/purescript-hylograph-transitions/1fa36e3eb5edab352913b5c7abae2713134405cf";
      flake = false;
    };
    purescript-hylograph-selection = {
      url = "github:afcondon/purescript-hylograph-selection/5836539e39dd59d5b8c9f1297abeeda0db1186ce";
      flake = false;
    };
    purescript-hylograph-layout = {
      url = "github:afcondon/purescript-hylograph-layout/d86ead14c603448dbf219110c7ee51bf08c4fa66";
      flake = false;
    };

    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = inputs@{ self, flake-utils, ... }:
    let
      build = import ./nix/build.nix { inherit inputs; };
    in
    {
      nixosModules.default = import ./nix/module.nix { inherit self; };
    }
    // flake-utils.lib.eachSystem build.systems build.perSystem;

  nixConfig = {
    extra-experimental-features = [ "nix-command flakes" ];
    allow-import-from-derivation = "true";
    extra-substituters = [
        "http://blade:8080/neoblade"
        "https://cache.nixos.org/"
        "https://cache.iog.io/"
        "https://cniry-nixos-raspberrypi-5.cachix.org"
        "https://nix-community.cachix.org"
        "https://nixos-raspberrypi.cachix.org"
    ];
    extra-trusted-public-keys = [
        "neoblade:f0SnhKCqTBJSyzhIRFJijoHrm89Kcm+brnMOfMWN3ZI="
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
        "iohk.cachix.org-1:DpRUyj7h7V830dp/i6Nti+NEO2/nhblbov/8MW7Rqoo="
        "cniry-nixos-raspberrypi-5.cachix.org-1:RhtIjevNLLzCritlR0g09w36gZ4cA3doXAL4x0ZolcY="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "nixos-raspberrypi.cachix.org-1:4iMO9LXa8BqhU+Rpg6LQKiGa2lsNh/j2oiYLNOQ5sPI="
    ];
  };
}