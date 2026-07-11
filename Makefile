MLTON      ?= mlton
BIN        := bin
LIBDIR     := lib/github.com/sjqtentacles/sml-tui
TEST_MLB   := test/sources.mlb
SRCS       := $(wildcard $(LIBDIR)/*.sml $(LIBDIR)/*.sig) $(wildcard test/*.sml) \
              $(TEST_MLB) $(LIBDIR)/sources.mlb

.PHONY: all test poly test-poly verify-identical all-tests example screenshot clean

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

example: $(BIN)/counter

$(BIN)/counter: $(SRCS) examples/counter.sml examples/sources.mlb | $(BIN)
	$(MLTON) -output $@ examples/sources.mlb

# Render a styled dashboard frame straight to a PNG (no terminal needed).
screenshot: $(BIN)/dashboard
	mkdir -p assets
	./$(BIN)/dashboard

$(BIN)/dashboard: $(SRCS) examples/dashboard.sml examples/render.sml examples/dashboard.mlb | $(BIN)
	$(MLTON) -output $@ examples/dashboard.mlb

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

poly: $(BIN)/test-poly

$(BIN)/test-poly: $(SRCS) tools/polybuild | $(BIN)
	sh tools/polybuild -o $@ $(TEST_MLB)

test-poly: $(BIN)/test-poly
	$(BIN)/test-poly

all-tests: test test-poly verify-identical

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -rf $(BIN)

# The dual-compiler contract: both suites must print byte-identical output.
# Recursive make -s captures the raw suite stdout regardless of poly strategy.
verify-identical:
	$(MAKE) -s test > $(BIN)/out-mlton.txt
	$(MAKE) -s test-poly > $(BIN)/out-poly.txt
	diff $(BIN)/out-mlton.txt $(BIN)/out-poly.txt
	@echo "byte-identical: OK"
