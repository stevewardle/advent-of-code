# Advent of Code 2026, in Tinsel (https://github.com/clstrfsck/tinsel).
#
# Pick the day with D=N. It defaults to today's date, so in December a plain
# `make new`, `make run` and so on work on the current puzzle.
#
#   make start D=1   wait for the puzzle to unlock, `new`, then open the puzzle page
#   make new D=1     download the input, then create day01.tin from the template
#   make input D=1   only download the input (../input/2026/y26d01.txt)
#   make run D=1     check the examples, then run the real input (the default)
#   make time D=1    time the real input only
#   make test D=1    check examples and accepted answers (`make test-all`: every day)
#   make check D=1   parse and check names, without running anything
#
# Inputs live in ../input/ (gitignored). Tinsel finds each one by walking up
# from the .tin file, using the year and day from its `day YYYY.D` line.
# Shared code can go in lib/, with `include "lib/whatever.tin"` in a day.

TINSEL  ?= tinsel
YEAR    := $(notdir $(CURDIR))
D       ?= $(shell date +%d)
DAY     := $(shell echo $(D) | sed 's/^0*//')
DD      := $(shell printf '%02d' $(DAY))
YY      := $(shell echo $(YEAR) | cut -c3-)
SRC     := day$(DD).tin
INPUT   := ../input/$(YEAR)/y$(YY)d$(DD).txt
SESSION := ../session-token
URL     := https://adventofcode.com/$(YEAR)/day/$(DAY)
# Advent of Code asks automated tools to identify themselves: add contact
# details here, or set AOC_USER_AGENT in the environment.
AOC_USER_AGENT ?= advent-of-code Makefile (curl)

.PHONY: run time test test-all check input new start
.DEFAULT_GOAL := run

run:
	$(TINSEL) run $(SRC)

time:
	time $(TINSEL) run --no-examples --time $(SRC)

test:
	$(TINSEL) test $(SRC)

test-all:
	$(TINSEL) test .

check:
	$(TINSEL) check $(SRC)

input: $(INPUT)

# The input first, so a failed download (before the unlock, say) leaves no
# solution file behind. Neither is replaced once it exists.
new: $(INPUT) $(SRC)

$(SRC): | $(INPUT)
	@sed -e 's/@YEAR@/$(YEAR)/g' -e 's/@DAY@/$(DAY)/g' day.tin.template > $@
	@echo "created $@"

# The cookie goes to curl through a config on stdin, so it never shows in `ps`.
# session-token holds the browser's `session` cookie value, with or without a
# leading `session=`. curl retries a busy site (429, 5xx, timeouts) itself; a
# rejected cookie (HTTP 400) fails straight away.
$(INPUT): | $(SESSION)
	@if [ $$(date -u +%Y%m%d%H) -lt $(YEAR)12$(DD)05 ]; then \
	  echo "$(YEAR) day $(DAY) unlocks at 05:00 UTC on $(YEAR)-12-$(DD)" >&2; exit 1; fi
	@mkdir -p $(dir $@)
	@session=$$(tr -d ' \t\r\n' < $(SESSION)); session=$${session#session=}; \
	code=$$(printf 'header = "Cookie: session=%s"\n' "$$session" | \
	    curl -sS -K - --retry 4 --retry-delay 10 -A "$(AOC_USER_AGENT)" \
	    -o $@.tmp -w '%{http_code}' $(URL)/input); \
	if [ "$$code" = 400 ]; then rm -f $@.tmp; \
	  echo "session cookie rejected (HTTP 400): log in to adventofcode.com and copy" \
	    "the 'session' cookie into $(SESSION)" >&2; exit 1; fi; \
	if [ "$$code" != 200 ]; then \
	  echo "download failed (HTTP $$code): $$(head -c 200 $@.tmp)" >&2; rm -f $@.tmp; exit 1; fi; \
	mv $@.tmp $@ && chmod -w $@ && echo "saved $@ ($$(wc -l < $@ | tr -d ' ') lines)"

# Waits until 5 seconds after the unlock (short sleeps, so a laptop that slept
# doesn't wake late), then does `new` and opens the puzzle in the browser.
start:
	@unlock=$$(date -j -u -f '%Y-%m-%d %H:%M:%S' '$(YEAR)-12-$(DD) 05:00:05' +%s); \
	if [ $$(date +%s) -lt $$unlock ]; then \
	  echo "waiting for $(YEAR)-12-$(DD) 05:00:05 UTC; Ctrl-C to stop"; \
	  while [ $$(date +%s) -lt $$unlock ]; do \
	    left=$$((unlock - $$(date +%s))); sleep $$((left < 30 ? left : 30)); done; \
	fi; \
	$(MAKE) --no-print-directory new D=$(DAY) && open '$(URL)'
