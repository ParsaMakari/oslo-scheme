#!/bin/sh
echo "========================="
echo "PROFESSOR TESTS TP2"

cd "$(dirname "$0")/../.."

total=0
reussis=0

mkdir -p test/resultats_tp2

trap 'rm -rf test/resultats_tp2' EXIT

for fichier in test/extras/tp2-*.scm
do
    nom=$(basename "$fichier" .scm)
    programme="test/resultats_tp2/$nom"
    attendu="test/resultats_tp2/$nom.attendu"
    obtenu="test/resultats_tp2/$nom.obtenu"
    entree="test/extras/$nom.input"

    total=$((total + 1))

    # Récupérer la sortie attendue
    sed -n 's/^;//p' "$fichier" > "$attendu"

    # Compiler le fichier Scheme
    if ! { cp "$fichier" "$programme.scm" && ./bin/oslo "$programme.scm"; }
    then
        echo "COMPILATION ERROR: $nom"
        exit 1
    fi

    # Exécuter le programme
    if [ -f "$entree" ]
    then
    	if ! "$programme" < "$entree" > "$obtenu"
    	then
        	echo "RUNTIME ERROR: $nom"
        	exit 1
    	fi
    else
    	if ! "$programme" > "$obtenu"
    	then
        	echo "RUNTIME ERROR: $nom"
        	exit 1
    	fi
    fi

    # Vérifier la sortie
    if diff -q "$attendu" "$obtenu"
    then
        echo "OK: $nom"
        reussis=$((reussis + 1))
    else
        echo "ERROR: $nom"
        exit 1
    fi
done

echo "Professor TP2 tests: $reussis/$total passed"
