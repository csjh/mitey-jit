CXX ?= clang++
CXXFLAGS ?= -std=c++20 -O3

LTO ?= 0

ifeq ($(LTO),1)
BUILD_DIR := build-lto
LTO_FLAGS := -flto
else
BUILD_DIR := build
LTO_FLAGS :=
endif

COMMON_SOURCES = \
	backend/arm64/baseline.cpp \
	wasi.cpp \
	module.cpp \
	runtime.cpp \
	instance.cpp

MAIN_SOURCE = main.cpp
EXECUTOR_SOURCE = test/executor.cpp

MAIN_OBJECTS = $(patsubst %.cpp,$(BUILD_DIR)/%.o,$(MAIN_SOURCE) $(COMMON_SOURCES))
EXECUTOR_OBJECTS = $(patsubst %.cpp,$(BUILD_DIR)/%.o,$(EXECUTOR_SOURCE) $(COMMON_SOURCES))

CPPFLAGS ?=
CPPFLAGS += -I.
CXXFLAGS += $(LTO_FLAGS)
LDFLAGS ?=
LDFLAGS += $(LTO_FLAGS)

.PHONY: all clean run test

all: main executor

main: $(MAIN_OBJECTS)
	$(CXX) $(CXXFLAGS) $(LDFLAGS) $^ -o $@

executor: $(EXECUTOR_OBJECTS)
	$(CXX) $(CXXFLAGS) $(LDFLAGS) $^ -o $@

$(BUILD_DIR)/%.o: %.cpp
	@mkdir -p $(@D)
	$(CXX) $(CPPFLAGS) $(CXXFLAGS) -MMD -MP -c $< -o $@

-include $(MAIN_OBJECTS:.o=.d) $(EXECUTOR_OBJECTS:.o=.d)

run: main
	./main $(INPUT)

test: executor
	python test/run_tests.py

clean:
	rm -rf build build-lto main executor
