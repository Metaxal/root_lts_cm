#!/usr/bin/env bash
# Copyright 2026 DeepMind Technologies Limited.
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
# https://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# root-lts/tests/test_user_setup.sh
# End-to-end test of standard `raco pkg` installation, C pre-installer hook,
# offline idempotency, cross-checkout relinking, and `info.rkt` version-constraint
# recovery in an isolated working copy and isolated PLTUSERHOME.
#
# Pass `--offline` (or `make test-user-setup OFFLINE=1`) in network-isolated
# environments to serve dependency archives from a temporary local file://
# catalog built from the host user's already-cached Racket packages.

set -euo pipefail

OFFLINE=0
for arg in "$@"; do
  case "${arg}" in
    --offline) OFFLINE=1 ;;
    *)
      echo "Unknown option: ${arg}" >&2
      exit 2
      ;;
  esac
done

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"

BASE_TMP="${TMPDIR:-/tmp}"
SANDBOX_DIR="$(mktemp -d "${BASE_TMP%/}/root-lts-user-setup-XXXXXX")"
ISOLATED_HOME="${SANDBOX_DIR}/pltuserhome"
TEST_REPO="${SANDBOX_DIR}/root-lts"

mkdir -p "${ISOLATED_HOME}" "${TEST_REPO}"

cleanup() {
  echo "Cleaning up isolated test sandbox (${SANDBOX_DIR})..."
  rm -rf "${SANDBOX_DIR}"
}
trap cleanup EXIT

echo "=== Preparing clean checkout in ${TEST_REPO} ==="
if [ -e "${REPO_ROOT}/.git" ]; then
  git -C "${REPO_ROOT}" ls-files -z | tar --null -C "${REPO_ROOT}" -T - -cf - | tar -xf - -C "${TEST_REPO}"
else
  tar -C "${REPO_ROOT}" --exclude='./xp_results' -cf - . | tar -xf - -C "${TEST_REPO}"
fi
rm -rf "${TEST_REPO}/xp_results" "${TEST_REPO}/root-lts/clib/libsoftmax.so"
find "${TEST_REPO}" -type f \( -name "*.zo" -o -name "*.dep" \) -delete

if [ "${OFFLINE}" -eq 1 ]; then
  CATALOG_DIR="${SANDBOX_DIR}/local-catalog"
  STAGE_DIR="${SANDBOX_DIR}/catalog-stage"
  ARCHIVE_DIR="${SANDBOX_DIR}/catalog-archives"
  mkdir -p "${CATALOG_DIR}/pkg" "${STAGE_DIR}" "${ARCHIVE_DIR}"
  echo "=== Building local offline test catalog from host user Racket packages ==="
  racket -e '
  (require pkg/lib setup/getinfo racket/file racket/path racket/set racket/string net/url)
  (define args (current-command-line-arguments))
  (define repo-root (vector-ref args 0))
  (define stage-dir (vector-ref args 1))
  (define archive-dir (vector-ref args 2))
  (define catalog-dir (vector-ref args 3))
  (define local-pkgs (set "assert2" "progress-bar" "shm" "root-lts"))
  (define user-db (read-pkgs-db (quote user)))
  (define needed (mutable-set))
  (define (visit-info! dir)
    (define info (and dir (directory-exists? dir) (get-info/full dir)))
    (when info
      (for ([field (in-list (list (quote deps) (quote build-deps) (quote implies)))])
        (for ([d (in-list (info field (lambda () null)))])
          (define name (if (pair? d) (car d) d))
          (when (and (string? name)
                     (not (set-member? local-pkgs name))
                     (hash-has-key? user-db name)
                     (not (set-member? needed name)))
            (set-add! needed name)
            (visit-info! (pkg-directory name)))))))
  (for ([lp (in-set local-pkgs)])
    (visit-info! (build-path repo-root lp)))
  (for ([name (in-list (sort (set->list needed) string<?))])
    (define raw-src (pkg-directory name))
    (define src (and raw-src (simple-form-path raw-src)))
    (when (and src
               (directory-exists? src)
               (file-exists? (build-path src "info.rkt")))
      (define staged (build-path stage-dir name))
      (copy-directory/files src staged)
      (delete-directory/files (build-path staged ".git") #:must-exist? #f)
      (for ([p (in-directory staged)]
            #:when (and (file-exists? p)
                        (or (path-has-extension? p #".zo")
                            (path-has-extension? p #".dep"))))
        (delete-file p))
      (pkg-create (quote zip) staged
                  #:source (quote dir)
                  #:pkg-name name
                  #:dest (path->complete-path archive-dir)
                  #:quiet? #t)
      (define zip-path (path->complete-path (build-path archive-dir (format "~a.zip" name))))
      (define cs-path (build-path archive-dir (format "~a.zip.CHECKSUM" name)))
      (define cs (string-trim (file->string cs-path)))
      (write-to-file
       (hash (quote name) name
             (quote source) (url->string (path->url zip-path))
             (quote checksum) cs)
       (build-path catalog-dir "pkg" name)
       #:exists (quote replace))))
  ' -- "${TEST_REPO}" "${STAGE_DIR}" "${ARCHIVE_DIR}" "${CATALOG_DIR}"
fi

export PLTUSERHOME="${ISOLATED_HOME}"
unset TMPDIR MAKELEVEL MAKEFLAGS MFLAGS

if [ "${OFFLINE}" -eq 1 ]; then
  CATALOG_URL="$(racket -e '(require net/url) (display (url->string (path->url (path->directory-path (vector-ref (current-command-line-arguments) 0)))))' -- "${CATALOG_DIR}")"
  raco pkg config -u --set catalogs "${CATALOG_URL}"
fi

cd "${TEST_REPO}"

echo "--> Step 1: Running 'make install' on fresh clone (verifying pre-installer builds libsoftmax.so)..."
make install 2>&1 | tee "${SANDBOX_DIR}/install.log"
if [ ! -f "${TEST_REPO}/root-lts/clib/libsoftmax.so" ]; then
  echo "FAIL: pre-installer.rkt did not build root-lts/clib/libsoftmax.so." >&2
  exit 1
fi

echo "--> Step 2: Running 'make test'..."
make test

echo "--> Step 3: Running 'make smoke-test'..."
make smoke-test

echo "--> Step 4: Verifying offline relinking and missing-package recovery (with unreachable catalog)..."
raco pkg config -u --set catalogs "http://127.0.0.1:1/unreachable-catalog/"
STALE_DIR="${SANDBOX_DIR}/deleted-checkout/progress-bar"
mkdir -p "${STALE_DIR}"
cp "${TEST_REPO}/progress-bar/info.rkt" "${STALE_DIR}/info.rkt"
raco pkg remove --batch --force --no-setup assert2
raco pkg update --batch --no-setup --link "${STALE_DIR}"
rm -rf "${SANDBOX_DIR}/deleted-checkout"
make install

if [ "${OFFLINE}" -eq 1 ]; then
  echo "--> Step 5: Verifying outdated define2 (v0.0 -> v0.2) upgrades automatically via info.rkt #:version..."
  raco pkg config -u --set catalogs "${CATALOG_URL}"
  D2_INFO="$(racket -e '(require pkg/lib) (display (build-path (pkg-directory "define2") "info.rkt"))')"
  rm -f "$(dirname "${D2_INFO}")/struct2.rkt"
  racket -e '
  (require pkg/lib racket/file racket/string)
  (define d2-info (build-path (pkg-directory "define2") "info.rkt"))
  (display-to-file (string-replace (file->string d2-info) "\"0.2\"" "\"0.0\"")
                   d2-info #:exists (quote truncate/replace))
  (define db-file (build-path (get-pkgs-dir (quote user)) "pkgs.rktd"))
  (define current (read-pkgs-db (quote user)))
  (define info (hash-ref current "define2"))
  (define stale-cs "0000000000000000000000000000000000000000")
  (define new-info
    (if (sc-pkg-info? info)
        (sc-pkg-info (pkg-info-orig-pkg info) stale-cs (pkg-info-auto? info) (sc-pkg-info-collect info))
        (pkg-info (pkg-info-orig-pkg info) stale-cs (pkg-info-auto? info))))
  (write-to-file (hash-set current "define2" new-info) db-file #:exists (quote replace))
  '
  make install
  test -f "$(dirname "${D2_INFO}")/struct2.rkt"
fi

echo "=== ALL CHECKS PASSED: Standard raco pkg setup verified! ==="
