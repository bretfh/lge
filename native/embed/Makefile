# SPDX-License-Identifier: GPL-3.0-or-later
PREFIX ?= /usr/local
CFLAGS ?= -O2
CPPFLAGS += $(shell pkg-config --cflags cairo) -I$(shell pkg-config --variable=includedir sdl3)
LDLIBS += -L$(shell pkg-config --variable=libdir sdl3) -lSDL3 $(shell pkg-config --libs cairo)
.PHONY: all check install
all: liblge-sdl.a

lge-sdl.o: lge-sdl.c lge-sdl.h
	$(CC) $(CPPFLAGS) $(CFLAGS) -fPIC -c $< -o $@
liblge-sdl.a: lge-sdl.o
	$(AR) rcs $@ $<
check: check.c liblge-sdl.a
	$(CC) $(CPPFLAGS) $(CFLAGS) $^ $(LDLIBS) -o check-host
	SDL_VIDEO_DRIVER=dummy ./check-host
install: liblge-sdl.a
	install -d $(PREFIX)/lib $(PREFIX)/include
	install -m644 liblge-sdl.a $(PREFIX)/lib/
	install -m644 lge-sdl.h $(PREFIX)/include/
