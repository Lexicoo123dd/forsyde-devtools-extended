CC = gcc
CFLAGS = -O2 -Iinclude

SOURCES = $(wildcard *.c)
TARGETS = $(SOURCES:.c=)

all: $(TARGETS)

%: %.c
	$(CC) $(CFLAGS) -o $@ -lm $<

clean:
	rm -f $(TARGETS)

.PHONY: all clean
