
# sudo pacman -S ntfs-3g
sudo mkdir -p /run/media/serhii/1AB5DE9C5C1DD3329 && \
    sudo mount -t ntfs-3g /dev/sda1 /run/media/serhii/1AB5DE9C5C1DD3329


sudo mount -t ntfs-3g -o uid=$(id -u),gid=$(id -g) /dev/sdc1 /run/media/serhii/1AB5DE9C5C1DD3329
sudo umount /dev/sdc1