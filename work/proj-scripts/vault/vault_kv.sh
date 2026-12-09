#!/usr/bin/env bash
# Print a Vault KV secret as JSON. Logs in when there is no valid token.
# Keeps one token per host, so switching servers needs no re-login.
#
# Usage: vault_kv.sh <vault-url> <username> [-field=<name>] [-nocolor] <path>
#   -field=<name>  print only the value of this field (raw, not JSON)
#   -nocolor       no colors in the output
#   -help          show help
#
#   alias vault-dev='~/dotfiles/work/proj-scripts/vault/vault_kv.sh https://vault-dev.example.com my-user'
#   vault-dev secret/my-app
#   vault-dev -field=password secret/my-app
#
# Login method: $VAULT_LOGIN_METHOD (default: ldap).

set -euo pipefail

help() {
    cat <<EOF
Usage: $(basename "$0") <vault-url> <username> [options] <path>

Print the Vault KV secret at <path> as JSON. Asks for your password when
there is no valid token for <vault-url>; tokens are kept per host in
~/.vault-tokens/, so switching servers needs no re-login.

Arguments:
  <vault-url>     Vault server URL, e.g. https://vault-dev.example.com
  <username>      username for login
  <path>          secret path, e.g. secret/my-app

Options (before or after <path>):
  -field=<name>   print only the value of this field (plain text, not JSON)
  -nocolor        no colors in the output
  -help           show this help

Environment:
  VAULT_LOGIN_METHOD  login method (default: ldap)

Examples:
  alias vault-dev='$0 https://vault-dev.example.com my-user'
  vault-dev secret/my-app
  vault-dev -field=password secret/my-app
  vault-dev -nocolor secret/my-app
EOF
}

usage() {
    echo "Usage: $(basename "$0") <vault-url> <username> [-field=<name>] [-nocolor] [-help] <path>" >&2
    exit 1
}

for arg in "$@"; do
    case "$arg" in
        -help | --help | -h)
            help
            exit 0
            ;;
    esac
done

[[ $# -ge 3 ]] || usage

export VAULT_ADDR="${1%/}"
user="$2"
shift 2

field=""
jq_opts=()
secret_path=""
for arg in "$@"; do
    case "$arg" in
        -field=*) field="${arg#-field=}" ;;
        -nocolor) jq_opts+=(-M) ;;
        -*) usage ;;
        *)
            [[ -z "$secret_path" ]] || usage
            secret_path="$arg"
            ;;
    esac
done
[[ -n "$secret_path" ]] || usage

host="${VAULT_ADDR#*://}"
token_file="$HOME/.vault-tokens/${host%%/*}"

VAULT_TOKEN="$(cat "$token_file" 2>/dev/null || true)"
export VAULT_TOKEN

if ! vault token lookup >/dev/null 2>&1; then
    echo "Login to $VAULT_ADDR" >&2
    # -token-only = -no-store -field=token, without the "token was not stored" warning
    VAULT_TOKEN="$(VAULT_TOKEN='' vault login -method="${VAULT_LOGIN_METHOD:-ldap}" \
        -token-only username="$user")"
    (umask 077 && mkdir -p "${token_file%/*}" && echo "$VAULT_TOKEN" >"$token_file")
fi

data="$(vault kv get -format=json "$secret_path")"

if [[ -n "$field" ]]; then
    jq -r "${jq_opts[@]+"${jq_opts[@]}"}" --arg f "$field" '(.data.data // .data)
        | if has($f) then .[$f] else error("no field \"\($f)\" in the secret") end' <<<"$data"
else
    jq "${jq_opts[@]+"${jq_opts[@]}"}" '.data.data // .data' <<<"$data"
fi
