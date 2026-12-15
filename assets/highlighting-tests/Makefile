# GNU Make fixture: targets, prerequisites, expansions, and escaped comments.
# Note: compile first; the colon must not make this a target.
# This comment continues: \
not_a_target: this is still part of the comment
SOURCES = src/main.c \
          src/support.c # this comment continues with the assignment
OBJECTS := $(SOURCES:.c=.o)
HASHED := literal\#hash # the escaped hash is not a comment
.DEFAULT_GOAL := all

.PHONY: all clean
all: $(OBJECTS) | build-dir
	@echo "building $@ from $< ($^)"
	+$(MAKE) -C subdir
	-failing-command || true

%.o: %.c include/config.h
	$(CC) $(CPPFLAGS) -c $< -o $@

prereq-$(ARCH).o: src-$(ARCH).c
inline: prereq-$(ARCH).o ; @echo hello $@

ifeq ($(DEBUG),1)
CFLAGS += -g
else ifeq ($(OPTIMIZE),1)
CFLAGS += -O2
else
CFLAGS += -O0
endif

include config.mk
-include optional.mk

define emit-message
echo "generated for $@"
endef

clean:
	rm -f $(OBJECTS)
