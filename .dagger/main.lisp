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
      (sh (format nil "./lge check ~A >/tmp/log 2>&1 || { grep -vE '^ *[0-9]+: ' /tmp/log | tail -c 60000 >&2; exit 1; }; cat /tmp/log" suites))
      dagger:stdout))

(dagger:register 'systems '((source :directory)) :directory)
(dagger:register 'environment '((source :directory)) :container)
(dagger:register 'check '((source :directory) (suites :string)) :string)
