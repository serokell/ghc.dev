# shellcheck shell=bash
# Uploads the site in $SITE to the bucket $CDN_BUCKET and has the CloudFront
# distribution $CDN_DISTRIBUTION_ID drop its old copies: the outputs of
# main.nix. Run as `nix run .#deploy`, which sets SITE to the site it builds.
#
# The playground's files that are named by their content's hash (scripts,
# compilers, their runtime and the list of them) never change, so browsers
# keep them without asking again; its page, which names them, they ask about
# each time, and it goes up after them.
#
# Hashed files that the site no longer has are deleted once they are a week
# old: a page opened before a deploy still names them until it's reloaded.
# Every deploy uploads all the files again, so a file's age is how long ago
# a deploy last had it.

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

echo "+++ Deleting the playground's hashed files that the site dropped a week ago"
cutoff=$(date -u -d '7 days ago' +%Y-%m-%dT%H:%M:%S)
aws s3api list-objects-v2 --bucket "${CDN_BUCKET#s3://}" --prefix playground/ \
  --query 'Contents[].[Key, LastModified]' --output text \
| while read -r key modified; do
  file=${key#playground/}
  [[ $file =~ ^(assets/|rootfs-.*\.tgz$|wasm-[^/]*/|bundles-.*\.json$) ]] || continue
  [[ -e $SITE/playground/$file || ${modified:0:19} > "$cutoff" ]] && continue
  aws s3 rm "$CDN_BUCKET/$key"
done

echo "+++ Invalidating cache"
aws cloudfront create-invalidation --distribution-id "$CDN_DISTRIBUTION_ID" --paths '/*'
