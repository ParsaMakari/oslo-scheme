#!/bin/sh
set -eu

# On se place à la racine du projet
cd "$(dirname "$0")/../.."

# On prépare le dossier temporaire
mkdir -p test/resultats_tp3

total=0
reussis=0
echoues=0

# On parcours les deux programmes de tests
for nom in tp3-s2n tp3-n2s tp3-equal tp3-write tp3-eval
do
	fichier="test/extras_tp3/$nom.scm"
	programme="test/resultats_tp3/$nom"
	attendu="test/resultats_tp3/$nom.attendu"
	obtenu="test/resultats_tp3/$nom.obtenu"

	total=$((total + 1))

	# On récupère les résultats attendu
    sed -n '/^;;/d; s/^;//p' "$fichier" > "$attendu"

	# On compile le programme Schee
	if ! { cp "$fichier" "$programme.scm" && ./bin/oslo "$programme.scm"; }; then
		echo "COMPILATION ERROR: $nom"
		echoues=$((echoues + 1))
		continue
	fi

	# On exécute le programme
	if ! "$programme" > "$obtenu"; then
		echo "RUNTIME ERROR: $nom"
		echoues=$((echoues + 1))
		continue
	fi

	# On compare les résultats
	if diff -q "$attendu" "$obtenu" > /dev/null; then
		echo "OK: $nom"
		reussis=$((reussis + 1))
	else
		echo "WRONG OUTPUT: $nom"
		echoues=$((echoues + 1))
	fi
done

echo ""
echo "----- TP3 SUMMARY -----"
echo "Programs tested: $total"
echo "Passed: $reussis"
echo "Failed: $echoues"

# On signale au make si au moins un test échoue
if [ "$echoues" -gt 0 ]; then
    exit 1
fi
