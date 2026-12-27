#!/bin/sh
set -eu

cd "$(dirname "$0")/../.."

mkdir -p test/resultats_gc

total=0
reussis=0
echoues=0

for fichier in test/gc/test_*.scm
do
	nom=$(basename "$fichier" .scm)
	programme="test/resultats_gc/$nom"
	attendu="test/resultats_gc/$nom.attendu"
	obtenu="test/resultats_gc/$nom.obtenu"

	total=$((total + 1))

	sed -n '/^;[^;]/s/^;//p' "$fichier" > "$attendu"

	if ! { cp "$fichier" "$programme.scm" && ./bin/oslo "$programme.scm"; }; then
		echo "COMPILATION ERROR: $nom"
		echoues=$((echoues + 1))
		continue
	fi

	entree="test/gc/$nom.input"

	if [ -f "$entree" ]; then
		if ! "$programme" < "$entree" > "$obtenu"; then
			echo "RUNTIME ERROR: $nom"
			echoues=$((echoues + 1))
			continue
		fi
	else
		if ! "$programme" > "$obtenu"; then
			echo "RUNTIME ERROR: $nom"
			echoues=$((echoues + 1))
			continue
			fi
		fi

	if diff -q "$attendu" "$obtenu" > /dev/null; then
		echo "OK: $nom"
		reussis=$((reussis + 1))
	else
		echo "WRONG OUTPUT: $nom"
		echoues=$((echoues + 1))
	fi
done

echo ""
echo "----- GC PERSONAL TESTS SUMMARY -----"
echo "Files tested: $total"
echo "Passed: $reussis"
echo "Failed: $echoues"

rm -rf test/resultats_gc

if [ "$echoues" -gt 0 ]; then
    exit 1
fi
