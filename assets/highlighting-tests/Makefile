SOURCES = src/main.c \
          src/support.c
OBJECTS := $(SOURCES:.c=.o)
HASH := \# # Escaped hash

ifeq ($(DEBUG),1)
CFLAGS += -g
endif
-include config.mk

.PHONY: all clean
all: $(OBJECTS)
	@echo "Built $@"

%.o: %.c include/config.h
	$(CC) $(CFLAGS) -c $< -o $@

clean: ; rm -f $(OBJECTS)
