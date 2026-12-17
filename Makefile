# Build the Fortran PyAnts simulation.
FC     := gfortran
CC     := gcc
BUILD  := build
FFLAGS := -O2 -Wall -Wextra -std=f2008 -fimplicit-none -ffp-contract=off -Wno-compare-reals -J$(BUILD)
CFLAGS := -O2 -Wall $(shell pkg-config --cflags sdl2)
LIBS   := $(shell pkg-config --libs sdl2)

FOBJS := \
	$(BUILD)/random_mod.o \
	$(BUILD)/vector_mod.o \
	$(BUILD)/location_mod.o \
	$(BUILD)/entity_mod.o \
	$(BUILD)/agent_mod.o \
	$(BUILD)/world_mod.o \
	$(BUILD)/self_check_mod.o \
	$(BUILD)/sdl2_mod.o \
	$(BUILD)/main.o

.PHONY: all check clean

all: pyants

pyants: $(FOBJS) $(BUILD)/sdl_glue.o
	$(FC) -o $@ $(FOBJS) $(BUILD)/sdl_glue.o $(LIBS)

$(BUILD):
	mkdir -p $(BUILD)

$(BUILD)/sdl_glue.o: src/sdl_glue.c | $(BUILD)
	$(CC) $(CFLAGS) -c $< -o $@

$(BUILD)/random_mod.o: src/random_mod.f90 | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/vector_mod.o: src/vector_mod.f90 | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/location_mod.o: src/location_mod.f90 | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/entity_mod.o: src/entity_mod.f90 $(BUILD)/vector_mod.o | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/agent_mod.o: src/agent_mod.f90 $(BUILD)/entity_mod.o $(BUILD)/vector_mod.o | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/world_mod.o: src/world_mod.f90 $(BUILD)/entity_mod.o $(BUILD)/vector_mod.o $(BUILD)/random_mod.o | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/self_check_mod.o: src/self_check_mod.f90 $(BUILD)/world_mod.o $(BUILD)/agent_mod.o $(BUILD)/location_mod.o $(BUILD)/entity_mod.o $(BUILD)/vector_mod.o $(BUILD)/random_mod.o | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/sdl2_mod.o: src/sdl2_mod.f90 | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/main.o: src/main.f90 $(BUILD)/self_check_mod.o $(BUILD)/sdl2_mod.o $(BUILD)/world_mod.o | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

check: pyants
	./pyants --self-check
	SDL_VIDEODRIVER=offscreen ./pyants --draw-check --seed 1
	./pyants --headless --steps 50 --seed 1

clean:
	rm -rf $(BUILD) pyants
