REBAR := $(shell command -v rebar3 2>/dev/null)
ifeq ($(REBAR),)
REBAR := ./rebar3
endif
REBAR_URL ?= https://s3.amazonaws.com/rebar3/rebar3

.PHONY: all compile shell test dialyzer xref clean edoc

all: compile

compile: $(REBAR)
	$(REBAR) compile

shell: $(REBAR)
	$(REBAR) shell

test: $(REBAR)
	$(REBAR) ct --config rebar.test.config

dialyzer: $(REBAR)
	$(REBAR) as test dialyzer

xref: $(REBAR)
	$(REBAR) as test xref

clean: $(REBAR)
	$(REBAR) clean

edoc: $(REBAR)
	$(REBAR) edoc

./rebar3:
	@set -e; tmp="$@.$$$$"; trap 'rm -f "$$tmp"' EXIT; \
	  curl -fsSL "$(REBAR_URL)" -o "$$tmp"; \
	  chmod +x "$$tmp"; mv "$$tmp" "$@"
