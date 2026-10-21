#!/usr/bin/env bash
# Re-download the Chinook reference database and verify its SHA-256.
# The file is committed under test/fixtures; this script only exists to
# prove it is the unmodified upstream release (lerocha/chinook-database v1.4.5, MIT).
set -euo pipefail
cd "$(dirname "$0")/.."
url="https://github.com/lerocha/chinook-database/releases/download/v1.4.5/Chinook_Sqlite.sqlite"
dest="test/fixtures/Chinook_Sqlite.sqlite"
sha="bdf635be69850bd3be09c9a2dbeef7ddfb80036bd3ef3381383cd03b61e4a61a"
curl -fsSL -o "$dest" "$url"
echo "$sha  $dest" | sha256sum -c -
