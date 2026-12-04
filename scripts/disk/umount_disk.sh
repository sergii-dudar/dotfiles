#!/usr/bin/env bash
# Safely unmount a disk mounted at the given directory.
#
# Usage: umount_disk.sh <directory>
#
# Flushes pending writes, unmounts, and if it is a USB drive with nothing else
# mounted from it, powers the drive off so it can be unplugged.

set -euo pipefail

die() { echo "error: $*" >&2; exit 1; }

usage() {
    local name
    name=$(basename "$0")
    cat <<EOF
Safely unmount a disk mounted at a directory.

Usage:
  $name <directory>

Arguments:
  directory   The directory the disk is mounted at.

Examples:
  $name /mnt/t7
  $name ~/usb

What it does:
  - flushes pending writes and unmounts the disk
  - if it is a USB drive with no other partition mounted, powers it off
    so it is safe to unplug
  - if the directory is busy, lists the processes still using it

To see what is mounted where:  lsblk -f
EOF
}

case "${1:-}" in
    -h | --help) usage; exit 0 ;;
    "") usage; exit 1 ;;
esac
[[ $# -eq 1 ]] || { usage >&2; die "too many arguments"; }

target=$(realpath -m -- "$1")

device=$(findmnt -rno SOURCE -M "$target" | head -n1) || true
[[ -n $device ]] || die "nothing is mounted at $target"

echo "Flushing writes..."
sync

if ! sudo umount -- "$target"; then
    echo >&2
    echo "Could not unmount: something is still using $target." >&2
    echo "Close it and retry. Processes holding it open:" >&2
    sudo lsof +f -- "$target" 2>/dev/null | head -n 20 >&2 || true
    exit 1
fi
echo "Unmounted $device from $target"

[[ -b $device ]] || exit 0

# Whole disk behind the partition (the device itself if it has no partition table).
disk=$(lsblk -dpno PKNAME -- "$device" | xargs)
[[ -n $disk ]] || disk=$device

[[ $(lsblk -dno TRAN -- "$disk" | xargs) == usb ]] || exit 0

if lsblk -rno MOUNTPOINT -- "$disk" | grep -q .; then
    echo "Other partitions of $disk are still mounted, leaving it powered on."
    exit 0
fi

if udisksctl power-off -b "$disk"; then
    echo "$disk powered off, safe to unplug."
else
    echo "Unmounted, but could not power off $disk." >&2
fi