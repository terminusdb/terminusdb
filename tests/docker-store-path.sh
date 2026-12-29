#!/usr/bin/env bash
# Checks that a server image keeps its store where the user mounts it.
#
#   tests/docker-store-path.sh <image> [<image of an earlier release>]
#
# The mocha suite cannot see this: it runs against one container and never
# replaces it. With an earlier image, a store that it made must open as well.
set -euo pipefail

IMAGE=${1:?usage: docker-store-path.sh <image> [<earlier image>]}
EARLIER_IMAGE=${2:-}
NAME=terminusdb-store-path-$$
MOUNT=/app/terminusdb/storage
failures=0

clean_up() {
    docker rm -f "$NAME" >/dev/null 2>&1 || true
    docker volume rm -f "$NAME" >/dev/null 2>&1 || true
}
trap clean_up EXIT

report() {
    if [ "$1" = 0 ]; then
        echo "ok      $2"
    else
        echo "FAILED  $2"
        docker logs "$NAME" 2>&1 | tail -5 | cut -c1-300 | sed 's/^/        /'
        failures=$((failures + 1))
    fi
}

# start <image> <mount point> [docker options]: replaces the container, keeps the volume.
start() {
    local image=$1 mount=$2
    shift 2
    docker rm -f "$NAME" >/dev/null 2>&1 || true
    docker run -d --name "$NAME" -v "$NAME:$mount" -p 127.0.0.1::6363 \
        -e TERMINUSDB_ADMIN_PASS=root "$@" "$image" >/dev/null
    for _ in $(seq 60); do
        [ "$(docker inspect -f '{{.State.Running}}' "$NAME")" = true ] || return 1
        api /api/ok >/dev/null 2>&1 && return 0
        sleep 1
    done
    return 1
}

api() {
    local path=$1
    shift
    curl -sf -u admin:root "http://$(docker port "$NAME" 6363/tcp | head -1)$path" "$@"
}

create_database() {
    api /api/db/admin/kept -H 'Content-Type: application/json' -d '{"label":"kept","comment":""}' >/dev/null
}

has_database() {
    api /api/db/admin/kept >/dev/null
}

in_volume() {
    docker run --rm --entrypoint sh -v "$NAME:/volume" "$IMAGE" -c "$1"
}

check() {
    local what=$1 status=0
    shift
    "$@" || status=1
    report "$status" "$what"
}

keeps_data_in_the_mounted_folder() {
    start "$IMAGE" "$MOUNT" && create_database &&
        in_volume 'test -f /volume/db/STORAGE_VERSION' &&
        start "$IMAGE" "$MOUNT" && has_database
}

opens_a_store_of_an_earlier_release() {
    start "$EARLIER_IMAGE" "$MOUNT" && create_database &&
        start "$IMAGE" "$MOUNT" && has_database
}

keeps_data_in_the_folder_of_the_user() {
    start "$IMAGE" /data -e TERMINUSDB_SERVER_DB_PATH=/data && create_database &&
        in_volume 'test -f /volume/STORAGE_VERSION' &&
        docker exec "$NAME" test ! -e "$MOUNT/db" &&
        start "$IMAGE" /data -e TERMINUSDB_SERVER_DB_PATH=/data && has_database
}

leaves_a_folder_with_other_files_alone() {
    in_volume 'mkdir -p /volume/db && echo keep > /volume/db/file'
    start "$IMAGE" "$MOUNT" || true
    in_volume 'test -f /volume/db/file'
}

check 'data is in the mounted folder and outlives the container' keeps_data_in_the_mounted_folder
clean_up
if [ -n "$EARLIER_IMAGE" ]; then
    check "a store of $EARLIER_IMAGE opens" opens_a_store_of_an_earlier_release
    clean_up
fi
check 'TERMINUSDB_SERVER_DB_PATH decides when it is set' keeps_data_in_the_folder_of_the_user
clean_up
check 'files that are not a store are not deleted' leaves_a_folder_with_other_files_alone

[ "$failures" = 0 ]
