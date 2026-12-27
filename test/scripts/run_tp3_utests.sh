#!/bin/sh
set -eu

# On se place à la racine du projet
cd "$(dirname "$0")/../.."

# On crée le dossier temporaire des résultats
mkdir -p test/resultats_unit_tp3

total=0
reussis=0
echoues=0

# On parcours tous les fichiers de tests personnels du TP3
for fichier in test/unit_tp3/test_*.scm
do
	nom=$(basename "$fichier" .scm)
	programme="test/resultats_unit_tp3/$nom"
	attendu="test/resultats_unit_tp3/$nom.attendu"
	obtenu="test/resultats_unit_tp3/$nom.obtenu"

	total=$((total + 1))

	# On récupère les résultats attendus
	sed -n '/^;[^;]/s/^;//p' "$fichier" > "$attendu"

	# On compile le programme Scheme
	if ! { cp "$fichier" "$programme.scm" && ./bin/oslo "$programme.scm"; }; then
		echo "COMPILATION ERROR: $nom"
		echoues=$((echoues + 1))
		continue
	fi

	# On vérifie si le test possède un fichier d'entrée
	entree="test/unit_tp3/$nom.input"

	# On exécute le programme compilé
	if [ -f "$entree" ]; then
		# Programme avec entrée standard
		if ! "$programme" < "$entree" > "$obtenu"; then
			echo "RUNTIME ERROR: $nom"
			echoues=$((echoues + 1))
			continue
		fi
	else
		# On programme sans fichier d'entrée
		if ! "$programme" > "$obtenu"; then
			echo "RUNTIME ERROR: $nom"
			echoues=$((echoues + 1))
			continue
			fi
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
echo "----- TP3 PERSONAL TESTS SUMMARY -----"
echo "Files tested: $total"
echo "Passed: $reussis"
echo "Failed: $echoues"

# On retourne une erreur si au moins un test échoue
if [ "$echoues" -gt 0 ]; then
    exit 1
fi
