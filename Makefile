# Uses Ubuntu's GHC and Haskell packages: no cabal, stack or Hackage downloads.
GHC ?= /usr/bin/ghc
GHC_PKG ?= $(GHC)-pkg

# Ubuntu 26.04 also has crypton, a copy of cryptonite with the same module
# names, installed along with the HTTP libraries. GHC needs to be told which.
installed = $(shell $(GHC_PKG) list --simple-output $(1) 2>/dev/null)
CRYPTO = $(if $(and $(call installed,crypton),$(call installed,cryptonite)),-hide-package cryptonite)

build/hermit: $(wildcard src/*.hs src/Window/*.hs) src/keyring.c
	mkdir -p build
	$(GHC) $(CRYPTO) -O2 -threaded -split-sections -optl-s '-optl-Wl,-rpath,$$ORIGIN/../lib' \
	  -Wall -isrc -outputdir build -o $@ src/Main.hs src/keyring.c \
	  $(addprefix -optc,$(shell pkg-config --cflags libsecret-1)) -lsecret-1 -lglib-2.0

appimage: build/hermit
	sh packaging/build-appimage.sh

deps:
	sudo apt install ghc make curl file libghc-gi-gtk-dev libghc-aeson-dev \
	  libghc-gi-cairo-render-dev libghc-gi-cairo-connector-dev \
	  libghc-http-client-dev libghc-http-client-tls-dev libghc-network-uri-dev \
  libghc-cmark-gfm-dev libghc-cryptonite-dev libghc-memory-dev libghc-regex-tdfa-dev \
	  libsecret-1-dev pkg-config alsa-utils bubblewrap git

test:
	mkdir -p build/test
	$(GHC) -Wall -isrc -outputdir build/test -o build/test/folder test/FolderTest.hs
	build/test/folder
	$(GHC) -Wall -isrc -outputdir build/test/roomobj -o build/test/room test/RoomTest.hs
	build/test/room
	$(GHC) -Wall -isrc -outputdir build/test/themeobj -o build/test/theme test/ThemeTest.hs
	build/test/theme
	$(GHC) -Wall -isrc -outputdir build/test/namesobj -o build/test/names test/NamesTest.hs
	build/test/names
	$(GHC) -Wall -isrc -outputdir build/test/speechobj -o build/test/speech test/SpeechTest.hs
	build/test/speech
	$(GHC) -Wall -isrc -outputdir build/test/webobj -o build/test/web test/WebTest.hs
	build/test/web
	$(GHC) -Wall -isrc -outputdir build/test/sandboxobj -o build/test/sandbox-check test/SandboxTest.hs
	build/test/sandbox-check

clean:
	rm -rf build dist

.PHONY: appimage deps test clean
