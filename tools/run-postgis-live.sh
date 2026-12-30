#!/usr/bin/env bash
set -euo pipefail

image=postgis/postgis:17-3.5@sha256:01a6a70e41e6c4467c8f55f6063555ed72db2d6662cd0d571040d42eadaeb6f6
db=terradbi_live
password=terradbi_live_password
container=

cleanup() {
    if [[ -n "$container" ]]; then
        docker rm --force --volumes "$container" >/dev/null || return 1
        printf 'Removed PostGIS container %s\n' "$container"
    fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

docker version --format 'Docker Engine {{.Server.Version}}'
container=$(docker run --detach --publish 127.0.0.1::5432 \
    --env "POSTGRES_DB=$db" --env "POSTGRES_USER=$db" \
    --env "POSTGRES_PASSWORD=$password" "$image")
binding=$(docker port "$container" 5432/tcp)
printf 'PostGIS container %s at %s (%s)\n' "$container" "$binding" "$image"
docker inspect --format 'Image ID {{.Image}}' "$container"

# The image uses a socket-only server while initializing the extensions.
deadline=$((SECONDS + 60))
until timeout 5s docker exec \
    --env "PGPASSWORD=$password" --env PGCONNECT_TIMEOUT=2 "$container" \
    psql -h 127.0.0.1 -U "$db" -d "$db" -Atqc 'SELECT 1' >/dev/null 2>&1
do
    if (( SECONDS >= deadline )); then
        printf 'PostGIS did not become ready within 60 seconds.\n' >&2
        timeout 5s docker logs "$container" >&2
        exit 1
    fi
    sleep 1
done

PGPASSWORD="$password" Rscript --vanilla "$(dirname "$0")/postgis-live.R" \
    "$db" "${binding##*:}"
