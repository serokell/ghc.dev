# shellcheck shell=bash
# Preview the site in $SITE with nix run .#serve [-- PORT].

port=${1:-8080}
if ( : >"/dev/tcp/127.0.0.1/$port" ) 2>/dev/null; then
  echo "serve: warning: 127.0.0.1:$port is in use. Stop the other server to avoid sharing traffic." >&2
fi
exec caddy file-server --root "$SITE" --listen "127.0.0.1:$port"
