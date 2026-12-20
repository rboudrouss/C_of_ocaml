set -e
odoc=$1
for f in "$2"/*.cmti; do
  "$odoc" compile -I . -o "$(basename "$f" .cmti | sed 's/^s/S/').odoc" "$f"
done
for f in *.odoc; do "$odoc" link -I . "$f"; done
for f in *.odocl; do "$odoc" html-generate -o html "$f"; done
find html -type f | sort | xargs cat | sha256sum
