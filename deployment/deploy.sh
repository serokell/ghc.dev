# shellcheck shell=bash
# Uploads the site in $SITE to the bucket $CDN_BUCKET and has the CloudFront
# distribution $CDN_DISTRIBUTION_ID drop its old copies: the outputs of
# main.nix. Run as `nix run .#deploy`, which sets SITE to the site it builds.
#
# The playground's files that are named by their content's hash (scripts,
# compilers, their runtime and the list of them) never change, so browsers
# keep them without asking again; its page, which names them, they ask about
# each time, and it goes up after them.

echo "+++ Uploading the playground's hashed files"
aws s3 cp "$SITE/playground" "$CDN_BUCKET/playground/" --recursive \
  --exclude '*' --include 'assets/*' --include 'rootfs-*.tgz' --include 'wasm-*/*' --include 'bundles-*.json' \
  --cache-control 'public, max-age=31536000, immutable'

echo "+++ Uploading the rest of the playground"
aws s3 cp "$SITE/playground" "$CDN_BUCKET/playground/" --recursive \
  --exclude 'assets/*' --exclude 'rootfs-*.tgz' --exclude 'wasm-*/*' --exclude 'bundles-*.json' \
  --cache-control 'no-cache'

echo "+++ Uploading the rest of the site"
aws s3 cp "$SITE" "$CDN_BUCKET/" --recursive --exclude 'playground/*'

echo "+++ Invalidating cache"
aws cloudfront create-invalidation --distribution-id "$CDN_DISTRIBUTION_ID" --paths '/*'
