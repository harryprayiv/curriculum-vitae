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

  # Hylograph, for the pictures on the Why page. Built from the flake's
  # pinned sources so the versions do not depend on what purs-nix's own
  # package set happens to carry.
  hylograph-graph = build {
    name = "hylograph-graph";
    src.path = inputs.purescript-hylograph-graph;
    info.dependencies = with ps-pkgs; [
      arrays either foldable-traversable free graphs integers lists maybe numbers
      ordered-collections prelude tree-rose tuples
    ];
  };

  hylograph-transitions = build {
    name = "hylograph-transitions";
    src.path = inputs.purescript-hylograph-transitions;
    info.dependencies = with ps-pkgs; [
      arrays control effect either foldable-traversable integers maybe numbers
      ordered-collections prelude refs strings
    ];
  };

  hylograph-selection = build {
    name = "hylograph-selection";
    src.path = inputs.purescript-hylograph-selection;
    info.dependencies = with ps-pkgs; [
      arrays colors contravariant datetime effect either foldable-traversable free graphs
      integers lists maybe newtype nullable numbers ordered-collections prelude refs strings
      transformers tree-rose tuples typelevel-prelude unsafe-coerce web-dom web-events
      web-html web-pointerevents web-uievents
    ] ++ [ hylograph-graph hylograph-transitions ];
  };

  hylograph-layout = build {
    name = "hylograph-layout";
    src.path = inputs.purescript-hylograph-layout;
    info.dependencies = with ps-pkgs; [
      arrays either foldable-traversable foreign free integers lists maybe numbers
      ordered-collections prelude strings transformers tree-rose tuples
    ] ++ [ hylograph-graph ];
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
  numbers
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
  web-storage
  yoga-json
] ++ [
  hyrule
  deku-core
  deku-dom
  deku-css
  # purs-nix takes a package built here from this list only
  hylograph-graph
  hylograph-transitions
  hylograph-selection
  hylograph-layout
]
