#!/usr/bin/env bash
# Mount an external (USB) disk to the given directory.
#
# Usage: mount_disk.sh <directory> [device]
#
# The device is detected automatically: the unmounted USB partition is used,
# and if there are several you are asked to pick one. Pass the device
# explicitly (e.g. /dev/sdc1) to mount a non-USB partition.

set -euo pipefail

die() { echo "error: $*" >&2; exit 1; }

usage() {
    local name
    name=$(basename "$0")
    cat <<EOF
Mount an external (USB) disk to a directory.

Usage:
  $name <directory> [device]

Arguments:
  directory   Where to mount the disk. Created if it does not exist.
  device      Optional. Partition to mount, e.g. /dev/sdc1.
              If omitted, the unmounted USB partition is detected
              automatically (you are asked to pick if there are several).

Examples:
  $name /mnt/t7              # auto-detect the USB disk, mount to /mnt/t7
  $name ~/usb                # mount to a directory in your home
  $name /mnt/data /dev/sdb2  # mount a specific partition

What it does:
  - picks the right mount driver for the filesystem (NTFS goes through
    ntfs-3g, which also mounts volumes marked "dirty")
  - makes NTFS/FAT/exFAT files owned by you, so no sudo is needed to write
  - asks for the sudo password to do the mount itself

To see the available disks:  lsblk -f
To unmount:                  umount_disk.sh <directory>
EOF
}

case "${1:-}" in
    -h | --help) usage; exit 0 ;;
    "") usage; exit 1 ;;
esac
[[ $# -le 2 ]] || { usage >&2; die "too many arguments"; }

target=$(realpath -m -- "$1")
device="${2:-}"

field() { lsblk -dno "$1" -- "$2" 2>/dev/null | head -n1 | xargs; }

# Unmounted partitions (or whole disks) with a filesystem on USB drives.
usb_candidates() {
    local dev type disk
    while read -r dev type; do
        case "$type" in
            part) disk=$(lsblk -dpno PKNAME -- "$dev" | xargs) ;;
            disk) disk=$dev ;;
            *) continue ;;
        esac
        [[ $(field TRAN "$disk") == usb ]] || continue
        [[ -n $(field FSTYPE "$dev") ]] || continue
        [[ -z $(field MOUNTPOINT "$dev") ]] || continue
        echo "$dev"
    done < <(lsblk -rpno NAME,TYPE)
}

if [[ -z $device ]]; then
    mapfile -t found < <(usb_candidates)
    case ${#found[@]} in
        0) die "no unmounted USB partition found (check: lsblk -f)" ;;
        1) device=${found[0]} ;;
        *)
            echo "Several USB partitions found:"
            for dev in "${found[@]}"; do
                lsblk -dno NAME,SIZE,FSTYPE,LABEL -- "$dev"
            done
            PS3="Which one to mount? "
            select device in "${found[@]}"; do
                [[ -n $device ]] && break
            done
            ;;
    esac
fi

[[ -b $device ]] || die "$device is not a block device"

mounted_at=$(field MOUNTPOINT "$device")
[[ -z $mounted_at ]] || die "$device is already mounted at $mounted_at"
if mountpoint -q -- "$target" 2>/dev/null; then
    die "something is already mounted at $target"
fi

fstype=$(field FSTYPE "$device")
[[ -n $fstype ]] || die "no filesystem detected on $device"

# Filesystems without Unix permissions: make the files belong to the current user.
owner="uid=$(id -u),gid=$(id -g)"
case "$fstype" in
    ntfs)
        # ntfs-3g mounts volumes with the "dirty" flag set; kernel ntfs3 refuses them.
        if command -v mount.ntfs-3g >/dev/null; then
            mount_args=(-t ntfs-3g -o "$owner")
        else
            mount_args=(-t ntfs3 -o "$owner")
        fi
        ;;
    vfat | exfat) mount_args=(-t "$fstype" -o "$owner") ;;
    *) mount_args=(-t "$fstype") ;;
esac

sudo mkdir -p -- "$target"
sudo mount "${mount_args[@]}" -- "$device" "$target"

echo "Mounted $device ($fstype, $(field SIZE "$device")) at $target"