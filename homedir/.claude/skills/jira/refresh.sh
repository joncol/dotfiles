#!/usr/bin/env bash
set -euo pipefail

# Refreshes the Jira OAuth access token if expired.
# Outputs the current valid access token to stdout.

TOKEN_FILE="$HOME/.claude/jira-tokens.json"

if [[ ! -f "$TOKEN_FILE" ]]; then
  echo "Error: No tokens found. Run auth.sh first." >&2
  exit 1
fi

# Print the value of an `env` entry from the Claude Code settings files,
# in the order of precedence that Claude Code uses: the project's local
# settings, the project's settings, then the user's. Claude Code sets these
# for its own sessions only, so a program that Claude Code does not start
# (for example loupe) must read them here. Prints nothing if no file has it.
setting_env() {
  local root
  root=$(git rev-parse --show-toplevel 2>/dev/null || pwd)
  python3 - "$1" \
    "$root/.claude/settings.local.json" "$root/.claude/settings.json" \
    "$HOME/.claude/settings.local.json" "$HOME/.claude/settings.json" <<'PY'
import json, sys
name, *paths = sys.argv[1:]
for path in paths:
    try:
        with open(path) as f:
            value = (json.load(f).get("env") or {}).get(name)
    except (OSError, ValueError):
        continue
    if value:
        print(value)
        break
PY
}

# Read current tokens
TOKENS=$(cat "$TOKEN_FILE")
ACCESS_TOKEN=$(echo "$TOKENS" | python3 -c "import sys,json; print(json.load(sys.stdin)['access_token'])")
REFRESH_TOKEN=$(echo "$TOKENS" | python3 -c "import sys,json; print(json.load(sys.stdin)['refresh_token'])")
EXPIRES_AT=$(echo "$TOKENS" | python3 -c "import sys,json; print(json.load(sys.stdin)['expires_at'])")
CLOUD_ID=$(echo "$TOKENS" | python3 -c "import sys,json; print(json.load(sys.stdin)['cloud_id'])")
SITE_NAME=$(echo "$TOKENS" | python3 -c "import sys,json; print(json.load(sys.stdin).get('site_name', ''))")

NOW=$(python3 -c "import time; print(int(time.time()))")

# Refresh if expired (with 60s buffer)
if (( NOW >= EXPIRES_AT - 60 )); then
  # Only a refresh needs the client credentials. A valid access token works
  # without them.
  JIRA_OAUTH_CLIENT_ID="${JIRA_OAUTH_CLIENT_ID:-$(setting_env JIRA_OAUTH_CLIENT_ID)}"
  JIRA_OAUTH_CLIENT_SECRET="${JIRA_OAUTH_CLIENT_SECRET:-$(setting_env JIRA_OAUTH_CLIENT_SECRET)}"
  if [[ -z "$JIRA_OAUTH_CLIENT_ID" || -z "$JIRA_OAUTH_CLIENT_SECRET" ]]; then
    echo "Error: The access token has expired, and JIRA_OAUTH_CLIENT_ID and" >&2
    echo "JIRA_OAUTH_CLIENT_SECRET are not set, in the environment or in the env" >&2
    echo "of the Claude Code settings (.claude/settings.local.json)." >&2
    exit 1
  fi
  # The body goes through stdin (`--data @-`), not the command line, where
  # other users could see the secret and the refresh token in `ps`.
  # `|| true`: with `set -e`, a failed command in `$(...)` ends the script
  # without a message. The check below reports the failure.
  TOKEN_RESPONSE=$(printf '{"grant_type": "refresh_token", "client_id": "%s", "client_secret": "%s", "refresh_token": "%s"}' \
      "$JIRA_OAUTH_CLIENT_ID" "$JIRA_OAUTH_CLIENT_SECRET" "$REFRESH_TOKEN" |
    curl -sS -X POST "https://auth.atlassian.com/oauth/token" \
      -H "Content-Type: application/json" --data @- 2>&1) || true

  # One field of the response, or nothing if it is missing or the response
  # is not JSON.
  field() {
    echo "$TOKEN_RESPONSE" | python3 -c "
import json, sys
try:
    value = json.load(sys.stdin).get(sys.argv[1])
except (ValueError, AttributeError):
    value = None
print(value if value is not None else '')" "$1"
  }

  NEW_ACCESS=$(field access_token)
  NEW_REFRESH=$(field refresh_token)
  NEW_EXPIRES_IN=$(field expires_in)
  NEW_EXPIRES_IN=${NEW_EXPIRES_IN:-3600}

  if [[ -z "$NEW_ACCESS" || -z "$NEW_REFRESH" ]]; then
    # Only the error fields: the whole response can hold tokens.
    REASON="$(field error) $(field error_description)"
    REASON="${REASON## }"
    REASON="${REASON%% }"
    REASON="${REASON%.}"
    if [[ -n "$REASON" ]]; then
      # Atlassian refused the refresh token: only a new login helps.
      echo "Error: Token refresh failed: $REASON. Run auth.sh to re-authorize." >&2
    elif echo "$TOKEN_RESPONSE" | python3 -c "import json, sys; json.load(sys.stdin)" 2>/dev/null; then
      # JSON, but no tokens and no OAuth error. Show none of it.
      echo "Error: Token refresh failed: the response has no tokens." >&2
    else
      # Not JSON: curl failed, or a proxy answered. Its message is the start
      # of the text. Try again later.
      echo "Error: Token refresh failed: no valid response (${TOKEN_RESPONSE:0:120})." >&2
    fi
    exit 1
  fi

  NEW_EXPIRES_AT=$(python3 -c "import time; print(int(time.time() + ${NEW_EXPIRES_IN}))")

  # Update token file (rotating refresh token)
  python3 -c "
import json
data = {
    'access_token': '${NEW_ACCESS}',
    'refresh_token': '${NEW_REFRESH}',
    'expires_at': ${NEW_EXPIRES_AT},
    'cloud_id': '${CLOUD_ID}',
    'site_name': '${SITE_NAME}'
}
with open('${TOKEN_FILE}', 'w') as f:
    json.dump(data, f, indent=2)
"
  chmod 600 "$TOKEN_FILE"
  ACCESS_TOKEN="$NEW_ACCESS"
  echo "Token refreshed." >&2
fi

echo "$ACCESS_TOKEN"
