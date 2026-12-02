#!/bin/sh
# Deterministic 12-char SHA1 build fingerprint of routine code & container definition
cd "${1:-.}" || exit 1
if   command -v sha1sum >/dev/null 2>&1; then H=sha1sum
elif command -v shasum  >/dev/null 2>&1; then H=shasum
elif command -v openssl >/dev/null 2>&1; then H="openssl dgst -sha1 -r"
else
  echo "ERROR: no sha1sum, shasum, or openssl tool available for build_id" >&2
  exit 1
fi

id="$(
  find Dockerfile entrypoint.sh init.R main_pasture.R main.R user_config_TEMPLATE.R config/knobs.json codes external/cascade-core tools \
    -type f \( -name '*.R' -o -name '*.sh' -o -name '*.json' -o -name '*.csv' -o -name '*.cpp' -o -name '*.h' -o -name 'Dockerfile' -o -name 'DESCRIPTION' -o -name 'NAMESPACE' \) \
    | LC_ALL=C sort \
    | while IFS= read -r f; do cat "$f"; done \
    | $H | cut -c1-12
)"
case "$id" in
  [0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f])
    echo "$id"
    ;;
  *)
    echo "ERROR: invalid build_id '$id' (expected 12 lowercase hex chars)" >&2
    exit 1
    ;;
esac

