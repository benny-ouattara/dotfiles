# Mail sync: mbsync -> notmuch -> afew, run from mcron every 5 minutes on both
# machines. On kite the Nix wrapper in kite.nix exports PATH, NOTMUCH_CONFIG
# and MAIL_LOG_DIR; on otter the mcron job in guix/home/config.scm runs this
# file with bash and sets NOTMUCH_CONFIG, and shepherd rotates the log.

lock_dir="$HOME/.cache/mail-sync.lock"
# Kept outside ~/.mail so that notmuch does not index the dumps as mail.
backup_dir="$HOME/.local/state/notmuch/tag-backups"

# One list per server. The servers are synced in parallel so that a stall on
# one does not hold up the others; accounts on the same server stay sequential
# to keep the number of simultaneous logins down.
mxroute="jcash-support jcash-ops jcash-compliance jcash-info jcash-fraud
         jcash-hr jcash-sales jcash-system jgroup-ben jgroup-system"
proton="jfund protonmail"
gmail="gmail"

# mcron fires every 5 minutes; skip if the previous run is still going,
# otherwise two mbsync processes race on the same maildirs and state files.
mkdir -p "$HOME/.cache"
if ! mkdir "$lock_dir" 2>/dev/null; then
  if [ -r "$lock_dir/pid" ] && ! kill -0 "$(cat "$lock_dir/pid")" 2>/dev/null; then
    rm -rf "$lock_dir"
    mkdir "$lock_dir" || exit 0
  else
    echo "mail-sync: previous run still active, skipping" >&2
    exit 0
  fi
fi
echo $$ > "$lock_dir/pid"

results=$(mktemp -d)
trap 'rm -rf "$lock_dir" "$results"' EXIT

# Sync the given groups in order; record each outcome as a file in $results.
sync_groups() {
  for group in "$@"; do
    err="$results/$group.err"
    if mbsync "$group" 2>"$err"; then
      : > "$results/$group.ok"
    else
      : > "$results/$group.failed"
    fi
    # The Proton Bridge channels talk cleartext to 127.0.0.1 by design; that
    # warning alone accounted for ~32k lines of the error log.
    grep -v 'Password is being sent in the clear' "$err" >&2 || true
    sleep 1
  done
}

# shellcheck disable=SC2086  # the lists are meant to be word-split
{
  sync_groups $mxroute &
  sync_groups $proton &
  sync_groups $gmail &
  wait
}

failed=""
synced=0
for group in $mxroute $proton $gmail; do
  if [ -f "$results/$group.ok" ]; then
    synced=$((synced + 1))
  else
    failed="$failed $group"
  fi
done

if [ -n "$failed" ]; then
  echo "mail-sync: FAILED groups:$failed" >&2
fi

if [ "$synced" -eq 0 ]; then
  echo "mail-sync: every group failed, skipping notmuch/afew" >&2
  exit 1
fi

notmuch new
# afew 3.0.1 imports the deprecated pkg_resources; the resulting UserWarning
# was most of mcron.err.log.
PYTHONWARNINGS="ignore::UserWarning" afew -n -t

# afew only sees new messages. Mail moved on the server (trashed, archived or
# marked as spam from a phone or webmail) is an existing message in a new
# folder, so give it the state of the folder it now lives in.
notmuch tag +trash -inbox -- 'tag:inbox and folder:/trash/ and not folder:/INBOX/'
notmuch tag +spam -inbox -- 'tag:inbox and folder:/spam/ and not folder:/INBOX/'
notmuch tag -inbox -- 'tag:inbox and folder:/archive/ and not folder:/INBOX/'

# Keep the inbox a working queue: mail that has been read, is not flagged and
# is over 30 days old is archived (the tag is removed; nothing is deleted or
# moved on the server).
notmuch tag -inbox -- 'tag:inbox and not tag:unread and not tag:flagged and date:..30d'

# Tags live only in the Xapian DB and are not re-downloadable; keep 14.
today=$(date +%F)
mkdir -p "$backup_dir"
if [ ! -f "$backup_dir/tags-$today.dump" ]; then
  notmuch dump --output="$backup_dir/tags-$today.dump"
  ls -1t "$backup_dir"/tags-*.dump | tail -n +15 | while read -r stale; do
    rm -f "$stale"
  done
fi

# launchd holds these open in append mode, so truncate in place rather than
# renaming: a rotated-away inode would keep receiving all future output.
for logf in ${MAIL_LOG_DIR:+"$MAIL_LOG_DIR/mcron.err.log" "$MAIL_LOG_DIR/mcron.out.log"}; do
  if [ -f "$logf" ] && [ "$(stat -c%s "$logf")" -gt 10485760 ]; then
    tail -c 2097152 "$logf" > "$logf.tmp" && cat "$logf.tmp" > "$logf"
    rm -f "$logf.tmp"
  fi
done

[ -z "$failed" ]
