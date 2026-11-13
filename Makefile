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

TMP_DIR := $(or $(TMPDIR),$(CURDIR)/xp_results/tmp)

PKGS = assert2 progress-bar shm root-lts
PKG_DIRS = ./assert2/ ./progress-bar/ ./shm/ ./root-lts/
RACO_JOBS ?= 4

.PHONY: all clib build install update link unlink clean fix-whitespace test test-all smoke-test test-user-setup

all: build

clib:
	$(MAKE) -C root-lts/clib

build:
	raco setup --no-docs -j $(RACO_JOBS) --pkgs $(PKGS)

install:
	@mkdir -p "$(TMP_DIR)"
	TMPDIR="$(TMP_DIR)" raco pkg install --batch --deps search-auto --skip-installed --no-setup $(PKG_DIRS)
	TMPDIR="$(TMP_DIR)" raco pkg update --batch --deps search-auto --no-docs -j $(RACO_JOBS) $(PKG_DIRS)

link: install

update:
	@mkdir -p "$(TMP_DIR)"
	TMPDIR="$(TMP_DIR)" raco pkg update --batch --auto --no-docs -j $(RACO_JOBS) $(PKG_DIRS)

unlink:
	raco pkg remove --batch --force $(PKGS) || true

clean:
	$(MAKE) -C root-lts/clib clean
	find $(PKGS) -type f \( -name "*.zo" -o -name "*.dep" \) -delete
	find $(PKGS) -depth -path "*/compiled*" -type d -exec rmdir {} + 2>/dev/null || true

fix-whitespace:
	racket root-lts/tests/check-source-hygiene.rkt --fix

test: build
	@mkdir -p "$(TMP_DIR)"
	TMPDIR="$(TMP_DIR)" raco test -j $(RACO_JOBS) $(PKGS)

test-all: test
	@mkdir -p "$(TMP_DIR)"
	TMPDIR="$(TMP_DIR)" raco test root-lts/replay-gui.rkt root-lts/log-analysis.rkt root-lts/gui/result-viz.rkt

smoke-test: build
	@mkdir -p "$(TMP_DIR)"
	TMPDIR="$(TMP_DIR)" racket root-lts/xps/stp5x5-3k.rkt \
		--no-save-cdb --bootstrap-iterations 1

test-user-setup:
	@./root-lts/tests/test_user_setup.sh $(if $(OFFLINE),--offline,)
