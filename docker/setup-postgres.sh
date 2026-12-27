#!/usr/bin/env bash
# Run once on the Docker host, before starting the PostgreSQL stack.
set -euo pipefail
umask 077
admin_password=$(openssl rand -hex 32)
password=$(openssl rand -hex 32)
dir=/etc/prigh-postgres
mkdir "$dir" # Refuse to replace credentials for an existing database.
cd "$dir"

printf '%s\n' "$admin_password" >admin
printf "CREATE ROLE prigh LOGIN PASSWORD '%s';\nCREATE DATABASE prigh OWNER prigh;\n" "$password" >init.sql
printf 'host=postgres dbname=prigh user=prigh password=%s\n' "$password" >conninfo

chmod 0400 admin init.sql conninfo
chown 999 admin init.sql # postgres:17-bookworm
chown "${1:-1000}" conninfo
