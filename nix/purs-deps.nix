# The PureScript dependencies of the frontend, for purs-nix. Keep this list
# and frontend/spago.yaml in step: spago.yaml is what an editor reads,
# this is what Nix builds.
{ inputs, purs-nix-instance }:

let
  inherit (purs-nix-instance) build ps-pkgs;

  hyrule = build {
    name = "hyrule";
    src.path = inputs.purescript-hyrule;
    info.dependencies = with ps-pkgs; [
      avar effect filterable free js-timers random web-html unsafe-reference web-uievents
    ];
  };

  deku-core = build {
    name = "deku-core";
    src.path = inputs.purescript-deku + "/deku-core";
    info.dependencies = with ps-pkgs; [ untagged-union ] ++ [ hyrule ];
  };

  deku-dom = build {
    name = "deku-dom";
    src.path = inputs.purescript-deku + "/deku-dom";
    info.dependencies = with ps-pkgs; [ web-touchevents web-pointerevents untagged-union ] ++ [ hyrule ];
  };

  deku-css = build {
    name = "deku-css";
    src.path = inputs.purescript-deku-css + "/deku-css";
    info.dependencies = with ps-pkgs; [ css ] ++ [ deku-core hyrule ];
  };

in
with ps-pkgs; [
  aff
  arrays
  console
  control
  css
  datetime
  effect
  either
  exceptions
  fetch
  fetch-yoga-json
  filterable
  foldable-traversable
  foreign
  foreign-object
  integers
  js-uri
  js-timers
  maybe
  newtype
  now
  ordered-collections
  prelude
  refs
  routing
  routing-duplex
  st
  strings
  transformers
  tuples
  web-dom
  web-events
  web-file
  web-html
  yoga-json
] ++ [
  hyrule
  deku-core
  deku-dom
  deku-css
]
