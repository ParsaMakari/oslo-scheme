#!/bin/sh
# Usage: ./oslo prog.scm produces the executable "prog"

if [ $# -ne 1 ]; then
    echo "usage: $0 <source.scm>" >&2
    exit 1
fi

# repo root (this script lives in <root>/bin)
dir="$(cd "$(dirname "$0")/.." && pwd)"
src="$1"
base="${src%.scm}"
asm="$base.s"

#try building asm with core-comp if fails return 1
if ! "$dir/bin/core-comp" < "$src" > "$asm"; then
    cat "$asm" >&2
    rm -f "$asm"
    exit 1
fi

#builing executable with gc and mmap
if ! gcc -nostdlib -static "$asm" "$dir/src/assets/mmap.s" \
         "$dir/src/assets/gc.s" -o "$base"; then
    rm -f "$asm"
    exit 1
fi

rm -f "$asm"
