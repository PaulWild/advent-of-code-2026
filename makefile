FC      := gfortran
FFLAGS  := -std=f2018 -Wall -Wextra -g -fcheck=all -fbacktrace
DAY     ?= 01
FOLDER  := day-$(DAY)
BUILD   := $(FOLDER)/build
SRCS    := $(wildcard $(FOLDER)/*.f90)
PROGRAM := $(FOLDER)/output

.PHONY: all run clean

all: run

$(PROGRAM): $(SRCS) | $(BUILD)
	$(FC) $(FFLAGS) -J$(BUILD) -o $@ $^

$(BUILD):
	mkdir -p $@

run: $(PROGRAM)
	cd $(FOLDER) && ./output

clean:
	rm -rf */output */build