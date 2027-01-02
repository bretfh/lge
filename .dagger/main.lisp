(defpackage #:lge-workflow
  (:use #:cl)
  (:import-from #:dagger #:->))
(in-package #:lge-workflow)

(dagger:defmodule lge)

;; Its C library is older than those of the systems people run, so what is built here starts there.
(defparameter *debian* "debian:bookworm-20261218-slim@sha256:8fc23199a66929a35c183c2592c022cd5a99f07fd512fc0e1b9cee4b7329fe2c")

(defun download (url sha256)
  (dagger.api:query.http :url url :checksum (format nil "sha256:~A" sha256)))

(defun sh (container script) (dagger:with-exec container (list "/bin/sh" "-ec" script)))

(defun told (container script)
  "Run SCRIPT and give what it wrote, or fail with the end of that and without the backtraces."
  (dagger:stdout (sh container (format nil "( set -e
~A
) >/tmp/log 2>&1 || { grep -vE '^ *[0-9]+: ' /tmp/log | tail -c 60000 >&2; exit 1; }; cat /tmp/log" script))))

(defun packages (container &rest names)
  (sh container (format nil "apt-get update -q && DEBIAN_FRONTEND=noninteractive apt-get install -qy --no-install-recommends ~{~A~^ ~} && rm -rf /var/lib/apt/lists" names)))

(defun debian (&optional (image *debian*)) (-> (dagger:container) (dagger:from image) (packages "ca-certificates" "bzip2" "xz-utils")))

(defun systems (source)
  "The Lisp libraries that ocicl.csv pins. They are source, so a newer Debian that can run ocicl fetches them."
  (-> (debian "debian:trixie-20261218-slim@sha256:faa19aad47c2bab02ff384beff2e98af8a452d6a089015a639b502e123d48979")
      (dagger:with-file "/tmp/ocicl.tar.gz" (download "https://github.com/ocicl/ocicl/releases/download/v2.21.0/ocicl-2.21.0-linux-amd64.tar.gz"
                                                      "a395043d1fe9cdb946a9434340b5965889ad7c8f99e42ce2cebc32038cf692e5"))
      (sh "mkdir /opt/ocicl && tar -xzf /tmp/ocicl.tar.gz -C /opt/ocicl && ln -s \"$(find /opt/ocicl -type f -name ocicl -perm -u+x)\" /usr/local/bin/ocicl")
      (dagger:with-file "/systems/ocicl.csv" (dagger:file source "ocicl.csv"))
      (dagger:with-workdir "/systems")
      (sh "cp ocicl.csv /tmp/pinned.csv && ocicl install && cmp ocicl.csv /tmp/pinned.csv && cp ocicl.csv ocicl/installed.csv")
      (dagger:subdirectory "/systems/ocicl")))

(defun sdl ()
  "SDL built to need nothing but the C library, and to find the screen and sound when it runs."
  (-> (debian)
      (packages "build-essential" "cmake" "pkg-config" "libasound2-dev" "libpulse-dev" "libwayland-dev" "wayland-protocols" "libxkbcommon-dev"
                "libx11-dev" "libxext-dev" "libxrandr-dev" "libxcursor-dev" "libxi-dev" "libxfixes-dev" "libegl-dev" "libgl-dev")
      (dagger:with-file "/tmp/sdl.tar.gz" (download "https://github.com/libsdl-org/SDL/releases/download/release-3.4.4/SDL3-3.4.4.tar.gz"
                                                    "ee712dbe6a89bb140bbfc2ce72358fb5ee5cc2240abeabd54855012db30b3864"))
      (sh "mkdir /sdl && tar -xzf /tmp/sdl.tar.gz -C /sdl --strip-components=1
cmake -S /sdl -B /build -DCMAKE_BUILD_TYPE=MinSizeRel -DSDL_SHARED=ON -DSDL_STATIC=OFF -DSDL_TEST_LIBRARY=OFF -DSDL_TESTS=OFF \\
  -DSDL_DISKAUDIO=OFF -DSDL_JACK=OFF -DSDL_SNDIO=OFF -DSDL_PIPEWIRE=OFF -DSDL_JOYSTICK=OFF -DSDL_HAPTIC=OFF -DSDL_SENSOR=OFF -DSDL_CAMERA=OFF \\
  -DSDL_HIDAPI=OFF -DSDL_RENDER=OFF -DSDL_KMSDRM=OFF -DSDL_X11_XSCRNSAVER=OFF -DSDL_X11_XTEST=OFF -DSDL_WAYLAND_LIBDECOR=OFF \\
  -DSDL_OFFSCREEN=ON -DSDL_OPENGL=ON
cmake --build /build -j\"$(nproc)\"
mkdir /out && cp -L /build/libSDL3.so.0 /out/ && strip /out/libSDL3.so.0")
      (dagger:subdirectory "/out")))

(defun cairo ()
  "Cairo without X11, which LGE does not draw with and a graphics driver brings its own copy of."
  (-> (debian)
      (packages "build-essential" "python3" "ninja-build" "pkg-config" "libpixman-1-dev" "libpng-dev" "libfreetype-dev" "libfontconfig-dev" "zlib1g-dev")
      (dagger:with-file "/tmp/cairo.tar.xz" (download "https://cairographics.org/releases/cairo-1.18.4.tar.xz"
                                                      "445ed8208a6e4823de1226a74ca319d3600e83f6369f99b14265006599c32ccb"))
      (dagger:with-file "/tmp/meson.tar.gz" (download "https://github.com/mesonbuild/meson/releases/download/1.9.1/meson-1.9.1.tar.gz"
                                                      "4e076606f2afff7881d195574bddcd8d89286f35a17b4977a216f535dc0c74ac"))
      (sh "mkdir /cairo /meson && tar -xJf /tmp/cairo.tar.xz -C /cairo --strip-components=1 && tar -xzf /tmp/meson.tar.gz -C /meson --strip-components=1
python3 /meson/meson.py setup /build /cairo --buildtype=release --auto-features=disabled -Dfontconfig=enabled -Dfreetype=enabled -Dpng=enabled -Dzlib=enabled
python3 /meson/meson.py compile -C /build cairo
mkdir /out && find /build/src -maxdepth 1 -type f -name 'libcairo.so.2.*' -exec cp {} /out/libcairo.so.2 ';'
strip /out/libcairo.so.2")
      (dagger:subdirectory "/out")))

(defun jscl ()
  "The compiler of the browser client. It asks git for its own commit, so its history stays."
  (dagger.api:git-ref.tree (dagger.api:git-repository.ref (dagger.api:query.git :url "https://github.com/jscl-project/jscl") :name "896f66eb75ae004ec5b21a3d6587a9171475f4ac")))

(defun environment (source)
  "Debian with SBCL, SDL, the Lisp libraries, already compiled, and what the tests run."
  (-> (debian)
      (packages "libcairo2" "libpangocairo-1.0-0" "libsoup-3.0-0" "libffi-dev" "libssl3" "libvulkan1" "mesa-vulkan-drivers" "libegl1" "libgl1" "libopengl0" "libgles2" "libegl-mesa0" "libgl1-mesa-dri" "fonts-dejavu-core" "glslang-tools" "spirv-cross"
                "gcc" "libc6-dev" "git" "curl" "chromium" "ffmpeg" "librsvg2-bin" "procps" "supercollider-server")
      (dagger:with-file "/tmp/node.tar.xz" (download "https://nodejs.org/dist/v22.24.0/node-v22.24.0-linux-x64.tar.xz"
                                                     "d97f6cf3dcda8aac8401ffc168b0e6b6debb387a10816752e40e4bc88de33fa2"))
      (sh "tar -xJf /tmp/node.tar.xz -C /usr/local --strip-components=1 --no-same-owner && rm /tmp/node.tar.xz")
      (dagger:with-env-variable "CHROME" "/usr/bin/chromium")
      (dagger:with-file "/tmp/sbcl.tar.bz2" (download "https://github.com/roswell/sbcl_bin/releases/download/2.6.8/sbcl-2.6.8-x86-64-linux-glibc2.31-binary.tar.bz2"
                                                      "56c7d656b2af04af2999161407ed5e8c7d01ee0a97d12697e20b9bdb0fda5334"))
      (sh "mkdir /tmp/sbcl && tar -xjf /tmp/sbcl.tar.bz2 -C /tmp/sbcl --strip-components=1 && cd /tmp/sbcl && sh install.sh >/dev/null && rm -r /tmp/sbcl*")
      (dagger:with-directory "/usr/local/lib/lge" (sdl))
      (sh "ln -s glslangValidator /usr/bin/glslang; echo /usr/local/lib/lge >/etc/ld.so.conf.d/lge.conf && ldconfig")
      (dagger:with-directory "/opt/jscl" (jscl))
      (dagger:with-env-variable "JSCL_HOME" "/opt/jscl/")
      (dagger:with-env-variable "HOME" "/root")
      (dagger:with-workdir "/lge")
      (dagger:with-directory "/lge/ocicl" (systems source))
      (dagger:with-file "/lge/ocicl.csv" (dagger:file source "ocicl.csv"))
      (dagger:with-file "/lge/lge" (dagger:file source "lge"))
      (dagger:with-file "/lge/lisp-graphics.asd" (dagger:file source "lisp-graphics.asd"))
      (dagger:with-file "/lge/tools/libraries.lisp" (dagger:file source "tools/libraries.lisp"))
      (dagger:with-exec '("./lge" "lisp" "--script" "tools/libraries.lisp"))))

(defun check (source suites)
  "Run LGE's own tests. SUITES names some of them, and is empty for all."
  (-> (environment source)
      (dagger:with-directory "/lge" source)
      (told (format nil "./lge check ~A" suites))))

(defun test-miser (base source compiler)
  "Build Egg with Miser, then run just the executable in a fresh copy of BASE."
  (let* ((egg (-> compiler
                  (dagger:with-directory "/lge" source)
                  (dagger:with-workdir "/lge")
                  (dagger:with-exec '("./lge" "build" "examples/egg" "/dist" "--miser"))
                  (dagger:file "/dist/egg")))
         (result (-> base
                     (dagger:with-workdir "/tmp")
                     (dagger:with-env-variable "SDL_VIDEO_DRIVER" "offscreen")
                     (dagger:with-env-variable "SDL_AUDIO_DRIVER" "dummy")
                     (dagger:with-file "/tmp/egg" egg)
                     (dagger:with-exec '("/tmp/egg" "--self-test"))
                     dagger:stdout)))
    (unless (search "PASS standalone application (Miser)" result :test #'char-equal)
      (error "Expected the standalone Miser self-test, got ~A" result))
    result))

(defun miser (source)
  "Verify that lge build --miser produces a runnable native application."
  (let* ((base (environment source))
         (compiler
           (-> base
               (packages "patch" "unzip")
               (dagger:with-file "/tmp/miser.zip"
                 (download "https://github.com/coalton-lang/miser/releases/download/v0.5.0/miser-linux-x64-glibc-v0.5.0.zip"
                           "a3c28d6cff0005e5535b4551adf60dd9584dc946dc00ff66bd1f57d322dbc625"))
               (sh "unzip -q /tmp/miser.zip -d /opt && chmod +x /opt/miser/miser /opt/miser/toolkit/miser-vm")
               (dagger:with-env-variable "PATH" "/opt/miser:/usr/local/bin:/usr/bin:/bin"))))
    (test-miser base source compiler)))

(defun studio (source)
  "Studio and what it needs in one folder, to run on a Linux with nothing but a graphics driver and a font."
  (-> (environment source)
      (packages "patchelf")
      (dagger:with-directory "/opt/cairo" (cairo))
      (dagger:with-env-variable "LGE_LIBRARIES" "/opt/cairo:/usr/local/lib/lge")
      (dagger:with-env-variable "LD_LIBRARY_PATH" "/opt/cairo:/usr/local/lib/lge")
      (dagger:with-directory "/lge" source)
      (sh "mkdir -p /out/lge-studio && SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy ./lge lisp --script tools/studio-package.lisp /out/lge-studio/lge-studio && rm -rf /out/lge-studio/build")
      (dagger:subdirectory "/out/lge-studio")))

(defun release (source version)
  "The finished Studio as an archive to give to people, with its checksum."
  (-> (environment source)
      (dagger:with-directory "/lge" source)
      (dagger:with-directory "/lge/output/release" (studio source))
      (dagger:with-exec (list "./lge" "lisp" "--script" "tools/studio-release.lisp" version))
      (sh "mkdir /dist && cp output/release/*.tar.gz output/release/*.sha256 /dist/")
      (dagger:subdirectory "/dist")))

(defun try (source)
  "Run the finished Studio where there is no Lisp, no source, no SDL, no Cairo and no Pango, and make a game with it."
  (-> (debian)
      (packages "libvulkan1" "mesa-vulkan-drivers" "libegl1" "libgles2" "libgl1-mesa-dri" "libegl-mesa0" "fonts-dejavu-core")
      (dagger:with-directory "/opt/lge" (studio source))
      (dagger:with-file "/opt/check.lisp" (dagger:file source "test/packaged-studio.lisp"))
      (dagger:with-env-variable "HOME" "/root")
      (dagger:with-env-variable "SDL_VIDEO_DRIVER" "offscreen")
      (dagger:with-env-variable "SDL_AUDIO_DRIVER" "dummy")
      (told "! ldconfig -p | grep -E 'libSDL3|libcairo|libpango'
ls -l /opt/lge /opt/lge/lib; du -sh /opt/lge
ldd /opt/lge/lib/* | grep 'not found' && exit 1
/opt/lge/lge-studio --self-test
LGE_STUDIO_PLUGIN=/opt/check.lisp /opt/lge/lge-studio --self-test")))

(dagger:register 'systems '((source :directory)) :directory)
(dagger:register 'environment '((source :directory)) :container)
(dagger:register 'studio '((source :directory)) :directory)
(dagger:register 'release '((source :directory) (version :string)) :directory)
(dagger:register 'try '((source :directory)) :string)
(dagger:register 'miser '((source :directory)) :string)
(dagger:register 'check '((source :directory) (suites :string)) :string)
