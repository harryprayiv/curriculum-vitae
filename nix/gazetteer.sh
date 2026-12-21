# Makes the gazetteer's three files from the GeoNames data in the
# geonamescache wheel. Run by nix/build.nix with the wheel, the extra
# regions file and the output directory as arguments. It needs unzip and
# jq and nothing else.
set -euo pipefail
wheel="$1"
extra="$2"
out="$3"
work="$(mktemp -d)"
unzip -q "$wheel" 'geonamescache/data/cities500.json' 'geonamescache/data/countries.json' 'geonamescache/data/us_states.json' -d "$work"
data="$work/geonamescache/data"
mkdir -p "$out"
# Most populous first; the id breaks ties, so the order is fixed.
jq -r '[.[]] | sort_by(-.population, .geonameid) | .[] | [.geonameid, .name, .countrycode, .admin1code, .latitude, .longitude, .population] | @tsv' "$data/cities500.json" > "$out/cities.tsv"
jq -r '[.[]] | sort_by(.iso) | .[] | [.iso, .name] | @tsv' "$data/countries.json" > "$out/countries.tsv"
jq -r '[.[]] | sort_by(.code) | .[] | ["US", .code, .name] | @tsv' "$data/us_states.json" > "$out/regions.tsv"
cat "$extra" >> "$out/regions.tsv"
test "$(wc -l < "$out/cities.tsv")" -gt 100000
