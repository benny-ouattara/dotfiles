# Encrypted restic backup to otter over SFTP of what cannot be re-downloaded:
# secrets and identity, mail (and notmuch tags), and ~/Sync.
#
#   kite-backup              back up, then apply the retention policy
#   kite-backup <restic...>  run any restic command against the repository,
#                            e.g. `kite-backup snapshots`,
#                                 `kite-backup restore latest --target /tmp/r`
#
# PATH is set by the Nix wrapper in kite.nix. The repository password is the
# pass entry restic/kite; without it the backups cannot be read, and the
# password store is itself inside the backup, so keep a copy elsewhere too.

export RESTIC_REPOSITORY="sftp:otter:/home/ben/backups/kite"
export RESTIC_PASSWORD_COMMAND="pass show restic/kite"

# restic's sftp backend runs whichever ssh is first on PATH, and the Nix
# build of restic puts its own OpenSSH there. That one rejects the macOS-only
# UseKeychain option in ~/.ssh/config, so name the system ssh explicitly.
restic() {
  command restic -o sftp.command="/usr/bin/ssh otter -s sftp" "$@"
}

if [ "$#" -gt 0 ]; then
  restic "$@"
  exit $?
fi

state_dir="$HOME/.local/state/backup"
stamp="$state_dir/last-success"
lock_dir="$HOME/.cache/kite-backup.lock"
max_age_days=3

notify() {
  /usr/bin/osascript -e "display notification \"$1\" with title \"Backup\"" >/dev/null 2>&1 || true
}

mkdir -p "$state_dir" "$HOME/.cache"
if ! mkdir "$lock_dir" 2>/dev/null; then
  if [ -r "$lock_dir/pid" ] && ! kill -0 "$(cat "$lock_dir/pid")" 2>/dev/null; then
    rm -rf "$lock_dir"
    mkdir "$lock_dir" || exit 0
  else
    echo "backup: previous run still active, skipping"
    exit 0
  fi
fi
echo $$ > "$lock_dir/pid"
trap 'rm -rf "$lock_dir"' EXIT

echo "backup: $(date '+%F %T') starting"

# Away from otter's network is normal for a laptop: skip quietly, but say so
# once the last good backup is getting old.
if ! /usr/bin/ssh -o BatchMode=yes -o ConnectTimeout=10 otter true 2>/dev/null; then
  echo "backup: otter unreachable, skipping"
  if [ -z "$(find "$stamp" -mtime -"$max_age_days" 2>/dev/null)" ]; then
    notify "otter has been unreachable and the last backup is over $max_age_days days old."
  fi
  exit 0
fi

if ! restic backup \
    --host kite \
    --tag scheduled \
    --exclude-caches \
    --exclude '.DS_Store' \
    --exclude "$HOME/.gnupg/S.*" \
    --exclude "$HOME/.gnupg/.#lk*" \
    --exclude "$HOME/.mail/.notmuch/xapian" \
    --exclude "$HOME/Sync/.stversions" \
    "$HOME/.password-store" \
    "$HOME/.gnupg" \
    "$HOME/.ssh" \
    "$HOME/.aws" \
    "$HOME/.mail" \
    "$HOME/.local/state/notmuch" \
    "$HOME/Sync"; then
  echo "backup: FAILED" >&2
  notify "Backup to otter failed. See ~/.logs/backup.err.log."
  exit 1
fi

touch "$stamp"

# The backup itself succeeded; a failed prune only delays reclaiming space.
restic forget --host kite --tag scheduled \
    --keep-daily 7 --keep-weekly 4 --keep-monthly 6 --prune \
  || echo "backup: prune failed (backup itself is fine)" >&2

echo "backup: $(date '+%F %T') done"
