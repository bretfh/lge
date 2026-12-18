#!/usr/bin/env bash
# Stdin is the Lisp owner's pipe. A hard exit closes it even if Lisp never
# unwinds. Only the fresh mktemp directory is ours to remove.
set -eu
profile=$1
shift
chrome=$1
shift
scratch=$(mktemp -d -- "${TMPDIR:-/tmp}/lge-headless.XXXXXXXX")
browser=
stop_browser() {
    trap - EXIT HUP INT TERM
    if [[ -n $browser ]]; then
        kill -TERM "$browser" 2>/dev/null || :
        for ((i=0; i<30; i++)); do
            kill -0 "$browser" 2>/dev/null || break
            sleep .1
        done
        if kill -0 "$browser" 2>/dev/null; then
            kill -KILL "$browser" 2>/dev/null || :
        fi
        wait "$browser" 2>/dev/null || :
    fi
    rm -rf -- "$scratch"
}
trap stop_browser EXIT
trap 'exit 1' HUP INT TERM
if [[ -z $profile ]]; then profile="$scratch/profile"; fi
# The Node client discovers its own DevToolsActivePort under this path.
if [[ ${LGE_REPORT_PROFILE:-0} == 1 ]]; then
    printf '%s' "$profile"
    exec >/dev/null
fi
# Lower priority under contention. Preserve full scheduling for benchmarks.
prefix=()
if [[ ${LGE_BROWSER_BENCHMARK:-0} != 1 ]]; then
    prefix=(nice -n 10)
    # Restrict software rasterisation to four CPUs from this process's
    # allowed set. Never assume the host grants us CPUs 0 through 3.
    if [[ " $* " == *" --use-angle=swiftshader "* ]] && command -v taskset >/dev/null && [[ -r /proc/self/status ]]; then
        cpus=$(awk '/^Cpus_allowed_list:/ {
            n=split($2, ranges, ",")
            for (i=1;i<=n && count<4;i++) {
                m=split(ranges[i], ends, "-")
                for (j=ends[1]; j<=ends[m] && count<4;j++) {
                    printf "%s%d", count ? "," : "", j
                    count++
                }
            }
        }' /proc/self/status)
        if [[ -n $cpus ]]; then prefix+=(taskset -c "$cpus"); fi
    fi
fi
printf 'Headless Chrome profile %q, removing temporary directory %q at exit\n' "$profile" "$scratch" >&2
"${prefix[@]}" "$chrome" "--user-data-dir=$profile" "--disk-cache-dir=$scratch/cache" \
    --disk-cache-size=16777216 --no-first-run --no-default-browser-check \
    --disable-background-networking --disable-component-update --disable-sync \
    "$@" </dev/null &
browser=$!
# Browser.close may arrive over CDP before the owner closes its pipe.
while kill -0 "$browser" 2>/dev/null; do
    if IFS= read -r -t .25 unused; then break; else status=$?; fi
    if ((status <= 128)); then break; fi
done
