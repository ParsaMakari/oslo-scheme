#!/bin/sh
echo "REPL UNIT TESTS"

cd "$(dirname "$0")/../.."

total=0
passed=0
failed=0

outdir="test/repl_results"
mkdir -p "$outdir"

trap 'rm -rf "$outdir"' EXIT

# Build bin/repl if needed
if ! make repl > /dev/null
then
    echo "REPL build failed"
    exit 1
fi

for file in test/repl_ut/*.scm
do
    name=$(basename "$file" .scm)
    input="$outdir/$name.input"
    expected="$outdir/$name.expected"
    actual="$outdir/$name.actual"

    total=$((total + 1))

    # Input: lines not starting with ;
    sed '/^;/d' "$file" > "$input"

    # Expected output: lines starting with ;
    sed -n 's/^;//p' "$file" > "$expected"

    if ! ./bin/repl < "$input" > "$actual.raw" 2>&1
    then
        echo "RUNTIME ERROR: $name"
        failed=$((failed + 1))
        continue
    fi

    # Strip "> " prompts and blank lines
    sed 's/^> //' "$actual.raw" | sed '/^$/d' > "$actual"
    sed -i.bak '/^$/d' "$expected" && rm -f "$expected.bak"

    if diff -q "$expected" "$actual" > /dev/null
    then
        echo "OK: $name"
        passed=$((passed + 1))
    else
        echo "FAIL: $name"
        diff "$expected" "$actual"
        failed=$((failed + 1))
    fi
done

echo "REPL unit tests: $passed/$total passed"

if [ "$failed" -ne 0 ]
then
    exit 1
fi
