CONTAINER_NAME=haskell-aoc
SRC=Main.hs AdventOfCode.cabal stack.yml haskell
TARGET=Day01
SETUP_STAMP_DIR ?= .setup-stamps
EXEC_ARGS ?= input.txt
YEAR_DIRS := $(patsubst %/,%,$(wildcard 202?/))
SETUP_YEAR_TARGETS := $(addprefix setup-,$(YEAR_DIRS))
all: $(TARGET)

$(TARGET): $(SRC)
	ghc -O3 $(SRC)

clean:
	$(RM) ./Day01 ./Day01.o ./Day01.hi

.PHONY: setup-root $(SETUP_YEAR_TARGETS)

setup-root: $(SETUP_STAMP_DIR)/setup-root

$(SETUP_STAMP_DIR)/setup-root: $(SRC) $(shell find haskell -print)
	mkdir -p $(SETUP_STAMP_DIR)
	docker cp Main.hs $(CONTAINER_NAME):/home/aoc/
	docker cp AdventOfCode.cabal $(CONTAINER_NAME):/home/aoc/
	docker cp stack.yml $(CONTAINER_NAME):/home/aoc/
	docker cp haskell/ $(CONTAINER_NAME):/home/aoc/
	touch $@

define SETUP_YEAR_RULE
setup-$(1): $(SETUP_STAMP_DIR)/setup-$(1)

$(SETUP_STAMP_DIR)/setup-$(1): $(shell find $(1) -print)
	mkdir -p $(SETUP_STAMP_DIR)
	docker cp $(1)/ $(CONTAINER_NAME):/home/aoc/
	touch $$@
endef

$(foreach year,$(YEAR_DIRS),$(eval $(call SETUP_YEAR_RULE,$(year))))

setup: setup-root $(SETUP_YEAR_TARGETS)

profile: setup
	docker exec -it $(CONTAINER_NAME) cabal build --enable-profiling
	docker exec -it $(CONTAINER_NAME) ./profile $(EXEC_ARGS)
	docker cp $(CONTAINER_NAME):/home/aoc/AdventOfCode.prof .

run: setup
	docker exec -it $(CONTAINER_NAME) cabal build
	docker exec -it $(CONTAINER_NAME) ./run $(EXEC_ARGS)

.PHONY: all $(TARGET) clean setup profile run
