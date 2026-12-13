#!/bin/bash
# Copyright 2019 Deepmind Technologies Limited.
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

set -euo pipefail

pushd iodine

archive_url="https://storage.googleapis.com/deepmind-research-iodine/iodine_checkpoints.zip"
expected_sha256="${IODINE_CHECKPOINTS_SHA256:-}"

case "${expected_sha256}" in
  ""|*[!0-9a-f]*)
    echo 'IODINE_CHECKPOINTS_SHA256 must be set to the 64-character lowercase SHA-256 digest of iodine_checkpoints.zip' >&2
    exit 1
    ;;
esac

if [ "${#expected_sha256}" -ne 64 ]; then
  echo 'IODINE_CHECKPOINTS_SHA256 must be a 64-character SHA-256 digest' >&2
  exit 1
fi

tmp_dir="$(mktemp -d)"
trap 'rm -rf "${tmp_dir}"' EXIT
archive="${tmp_dir}/iodine_checkpoints.zip"
extract_dir="downloaded_checkpoints"

wget --max-redirect=0 --output-document="${archive}" "${archive_url}"
printf '%s  %s\n' "${expected_sha256}" "${archive}" | sha256sum --check --status - || {
  echo 'iodine_checkpoints.zip failed SHA-256 verification' >&2
  exit 1
}

if unzip -Z1 "${archive}" | grep -E '(^/|(^|/)\.\.(/|$))' >/dev/null; then
  echo 'iodine_checkpoints.zip contains an unsafe path' >&2
  exit 1
fi

rm -rf "${extract_dir}"
mkdir -p "${extract_dir}"
unzip -q "${archive}" -d "${extract_dir}"

popd

