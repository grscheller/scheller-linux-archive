# System Admin Log: hamilton4

## Purpose

To rebuild my euler7 Arch Linux laptop using Pop!OS. Arch Linux has
served me well and I have learned much, but right now Pop!OS serves
better serving my needs on the hardware I have access to and my time
restraints.

Named after mathematician William Rowan Hamilton's discovery of the
Quaternions. The Quaternion number system form a four-dimensional
associative normed division algebra over the real numbers, and therefore
a ring, also a division ring and a domain. It was the first
non-commutative division algebra to be discovered. Basically, except for
not being commutative, it behaves like a Field. 

2024-11-30:

I needed to get my work information off of euler7. I used SSH for that.

Currently on euler7:

```fish
    $ lsblk
    NAME        MAJ:MIN RM   SIZE RO TYPE MOUNTPOINTS
    nvme0n1     259:0    0 476.9G  0 disk
    ├─nvme0n1p1 259:1    0   512M  0 part /boot
    ├─nvme0n1p2 259:2    0  16.1G  0 part [SWAP]
    └─nvme0n1p3 259:3    0 460.3G  0 part /
    nvme1n1     259:4    0  27.3G  0 disk
    └─nvme1n1p1 259:5    0  27.2G  0 part /home
```

I will carve it up differently. When the system was Windows the two nvme
drives were RAIDed together. I think the smaller drive is an optical
drive. Rough estimate:

* nvme0n1p1   /boot/efi     2G      0.5%
* nvme0n1p2   swap         20G        4%
* nvme0n1p3   /           100G       21%
* nvme0n1p4   /home       359G       74%
* nvme1n1p1   /var         27G      100%


I'll put /var on the smaller drive. On the big drive I'll put `swap`,
`/`, `/home`, and `/boot/efi` on it. I'll put `/root` and `/home` on
the larger drive.

F12 puts you into the UEFI. When the system was Maxwell4 I set up the
boot order so that I could boot off the USB stick without going into
UEFI firmware. Had to fix boot order.

Went through thru install but it never asked me to set up wifi. Sat at
a screen forever with a reboot choice and a grayed out shutdown choice.
What to do? After waiting about 10 minutes I pulled the USB and pressed
reboot. System boot failed. I rebooted with thumb drive in but system
came up on the hard drive. Boot failed, but I was left in an emergency
shell.

I thought maybe the Optimus hybrid Intel-NVIDIA setup had a problem. I did
a `journalctl -xb` but the only NVIDIA errors were just the usual
"taints the kernel" crap. Did see it try to access the USB Flash Drive.
Got a taint message regarding the "sd" driver too? Only the nvme0n1
partitions mounted, read only.

This stupid computer HAS NO ETHERNET PORT! Went to run iwctl, guess
what, not installed. I will go into the UEFI firmware again and try to
boot off the flash drive.

Rebooted. The boot order was changed back to booting off the hard drive.
I was not expecting this. Did the Pop!OS installer or the UEFI firmware
do this?

Install asked me if I wanted to do a fresh install or recover the last
install. I did the latter. Lets see if I can get ModemManager to connect
me to WiFi. 

Yes!

First steps I did after getting WiFi access were,

```fish
    $ sudo apt update
    $ sudo apt upgrade
    $ sudo apt install iwd neofetch
```

Neofetch and Cosmic DE tell me I have:

* Intel i&-105100 (8) 4.90 GHz CPU
* NVIDIA GeForce MX250
* Intel CometLake-UG72 (UHD Graphics)
* 1561 MiB Memory

2024-12-01:

The install did not set up mounting the `/var` partition.

```fish
    $ lsblk -f
    NAME          FSTYPE FSVER LABEL     UUID                                 FSAVAIL FSUSE% MOUNTPOINTS
    zram0                                                                                    [SWAP]
    nvme0n1
    ├─nvme0n1p1   vfat   FAT32           0365-F73A                               1.9G     4% /boot/efi
    ├─nvme0n1p2   swap   1               72a74e32-7b68-457f-8a53-8e33ee7c14ac
    │ └─cryptswap swap   1     cryptswap 9fbca8e4-b371-4820-bdcd-3f5e51ac357f                [SWAP]
    ├─nvme0n1p3   ext4   1.0             48746d86-adf0-4203-a5a3-ab0a1e4c8196     85G     8% /
    └─nvme0n1p4   ext4   1.0             14193911-92b7-4926-ae37-f4f83fa49b37  334.1G     0% /home
    nvme1n1
    └─nvme1n1p1   ext4   1.0             affc2f9f-43fa-4299-ade5-284a3a1747d8
```

Will need to edit `/etc/fstab`. Its contents are:

```bash
    # /etc/fstab: static file system information.
    #
    # Use 'blkid' to print the universally unique identifier for a
    # device; this may be used with UUID= as a more robust way to name devices
    # that works even if disks are added and removed. See fstab(5).
    #
    # <file system>  <mount point>  <type>  <options>  <dump>  <pass>
    PARTUUID=4f484256-99ea-424c-b3cd-b3ba044e3410  /boot/efi  vfat  umask=0077  0  0
    /dev/mapper/cryptswap  none  swap  defaults  0  0
    UUID=48746d86-adf0-4203-a5a3-ab0a1e4c8196  /  ext4  noatime,errors=remount-ro  0  1
    UUID=14193911-92b7-4926-ae37-f4f83fa49b37  /home  ext4  noatime,errors=remount-ro  0  0
```

Double check UUID label.

```bash
    # blkid
    /dev/nvme0n1p3: UUID="48746d86-adf0-4203-a5a3-ab0a1e4c8196" BLOCK_SIZE="4096" TYPE="ext4" PARTUUID="2efa19fe-9dcb-4df2-86a7-00798225ef75"
    /dev/nvme0n1p1: UUID="0365-F73A" BLOCK_SIZE="512" TYPE="vfat" PARTUUID="4f484256-99ea-424c-b3cd-b3ba044e3410"
    /dev/nvme0n1p4: UUID="14193911-92b7-4926-ae37-f4f83fa49b37" BLOCK_SIZE="4096" TYPE="ext4" PARTUUID="32163870-0182-40a9-ae8f-18aa844c07f4"
    /dev/nvme0n1p2: UUID="72a74e32-7b68-457f-8a53-8e33ee7c14ac" TYPE="swap" PARTUUID="d9973efb-ab99-4898-9398-6d3852b2d2be"
    /dev/mapper/cryptswap: LABEL="cryptswap" UUID="9fbca8e4-b371-4820-bdcd-3f5e51ac357f" TYPE="swap"
    /dev/nvme1n1p1: UUID="affc2f9f-43fa-4299-ade5-284a3a1747d8" BLOCK_SIZE="4096" TYPE="ext4" PARTUUID="4d9f2b91-7bd9-46ee-8a20-41cca6d09b18"
    /dev/zram0: UUID="8fa379eb-ea3a-4346-9909-709e7c55f8db" TYPE="swap"cWaffc2f9f-43fa-4299-ade5-284a3a1747d8
```

Added a line to mount `/var` in `/etc/fstab`. Also set the last field
for `/home` and `/var` to `2` so that both are checked when file system
checks need to be done.

```
    UUID=14193911-92b7-4926-ae37-f4f83fa49b37  /home  ext4  noatime,errors=remount-ro  0  2
    UUID=affc2f9f-43fa-4299-ade5-284a3a1747d8  /var  ext4  noatime,errors=remount-ro  0  2
```
Chicken or egg time.

Here is what I did next, a bit risky but I was wasting too much time
trying to figure out the modern equivalent of a "single user" run level.
I think it is "emergency repair?" or something like that. The forth
command below was based on a warning Pop!OS (Systemd?) gave me after the
mount command.

```bash
    # mv /var /var/old
    # mkdir /var
    # mount /var
    # systemctl daemon-reload
    # mv /var_old/* /var/
    mv: inter-device move failed: '/var_old/cache' to '/var/cache'; unable to remove target: Directory not empty
    mv: inter-device move failed: '/var_old/lib' to '/var/lib'; unable to remove target: Directory not empty
    mv: inter-device move failed: '/var_old/log' to '/var/log'; unable to remove target: Directory not empty
    mv: inter-device move failed: '/var_old/spool' to '/var/spool'; unable to remove target: Directory not empty
    mv: inter-device move failed: '/var_old/tmp' to '/var/tmp'; unable to remove target: Directory not empty
    # reboot
```

I forgot that since `/` and `/var` are now on different partitions
I would be ripping i-nodes out from under system processes. Bad boy.
After the reboot everything seems to be working fine.

## 2024-12-01:

I am repeating much of the "user environment" configurations I did on
noether2. I won't repeat them here, but some of the system wide ones
I will when I configure godel2.

## 2024-12-01:

Install some more utilities

```fish
    $ sudo apt install coreutils
    $ sudo apt install fd-find ripgrep
    $ sudo apt install alacritty
    $ sudo apt install nomacs
```

Now install a functional Neovim:

```fish
    $ sudo add-apt-repository ppa:neovim-ppa/unstable
    $ sudo apt install neovim wl-clipboard
    $ nvim --version
    Run "nvim -V1 -v" for more info
    NVIM v0.11.0-dev
    Build type: RelWithDebInfo
    LuaJIT 2.1.1703358377
```

Installed Nerd fonts `firacode` and `robotomono`. Used the Nerd Fonts
I downloaded and installed on noether2.

```bash
    # mkdir -p /usr/local/share/fonts/truetype/{firacode,robotomono}
    # cd /usr/local/share/fonts/truetype/firacode
    # unzip ~grs/catch/FireCode.zip
    # cd ../robotomono
    # unzip ~grs/catch/RobotoMono.zip/
```

Need to install my shell environments to get my ssh keys working, and
for my own sanity.

```fish
    $ cd
    $ mkdir devel
    $ cd devel
    $ git clone https://github.com/grscheller/dotfiles
    $ cd dotfiles/bin
    $ ./homeInstall
    $ bash
    $ ls -l /tmp
    total 60
    drwx------ 2 grs  grs  4096 Dec  1 17:37 ssh-Yb9MqTePOhTA
    ...
```

Now I have an ssh key agent running.

Went ahead and did an `dfInstall`. I forgot that this triggers nvim to
generate a spelling file. Neovim more or less configured itself. I ran
lazy and mason manually, but was still missing Treesitter.

Might as well finish getting Neovim working.

```fish
    $ sudo apt install fswatch nodejs npm
    $ sudo npm install -g neovim
    $ sudo npm install -g tree-sitter-cli
```

Except for the lack of Nerd Fonts, Neovim seems to be functioning OK.
When nvim is run in an alacritty terminal, Nerd fonts work great.

If I launch the cosmic-term from alacritty, nerd fonts work great there
too. OK, font problem happens when I have old cosmic-term terminals
sitting around from before I installed the nerd fonts.

## 2024-12-01:

Lets get fish installed.

```fish
    $ sudo apt install fish
    $ sudo usermod -s /usr/bin/fish grs
```

Sorted out some issues with ssh keys and got my GIT infrastructure
working. Cloned all my GitHub repos.

Got pyenv working, just repeated what I did for norther2.

## 2024-12-01:

Nvidia related service failing on boot:

```fish
    $ systemctl list-units|grep -i failed
    ● nvidia-powerd.service                                                                                                                                               loaded failed failed    nvidia-powerd service
```

Maybe `nvidia-powerd` does not support hamilton4 older Optimus hybrid
graphics. I will try and turn it off. From askUbuntu.com,

```fish
    $ sudo systemctl disable nvidia-powerd.service
    Removed "/etc/systemd/system/multi-user.target.wants/nvidia-powerd.service".
    $ reboot
```

## 2024-12-04:

Getting Avahi installed and hopefully auto configured.

```fish
    $ sudo apt-get install avahi-daemon avahi-discover avahi-utils libnss-mdns mdns-scan
```

Also, `nvidia-powerd` is failing on godel2, so I will re-enable it on
hamilton4.

```fish
   $ systemctl enable nvidia-powerd
```

Reboot.

## 2025-02-04:

I don't know what I am doing. From
[Meraki](https://documentation.meraki.com/MX/Client_VPN/Client_VPN_OS_Configuration)
website:

Configure Cisco Meraki client for PopOS/Ubuntu. Need

* xl2tpd to implement L2TP
* strongswan or libreswan to implement IPSec

Installed xl2tpd and libreswan packages via apt.

Next installed

* network-manager-l2tp-gnome

Then followed link to how to use Network Manager GUI.

Well, NM GUI seems to be asking me for some VPN configuration file.

Paven got client to work on Arch, but needed to start a Systemd service.
Looking at his e-mail...

## 2025-02-06:

From e-mail from Eric at CCTI: 

Hostname: catalyst-campus-<redacted>.dynamic-m.com

Downloaded Cisco Secure Client for Linux:

* cisco-secure-client-linux64-5.1.3.62-predeploy-k9.tar.gz

Did a manual install:

```fish
    sudo sh ./vpn_install.sh
```

Also installed based on info from Cisco Website:

```fish
    $ sudo apt install --upgrade xl2tpd
    $ sudo apt install --upgrade libreswan
    $ sudo apt install --upgrade network-manager-l2tp-gnome
    $ sudo apt install --upgrade vpnc vpnc-scripts
```

Probably not all needed, probably just the first two. Did not work until
I installed these (and rebooted).

## 2025-02-07:

Need to install DoD Certs. First install drivers for CAC reader.

```fish
    $ sudo apt install libccid opensc pcsc-tools
```

## 2025-02-12:

Following what I did on gauss17 on 2022-11-16.

```fish
    $ systemctl status pcscd.socket
    ● pcscd.socket - PC/SC Smart Card Daemon Activation Socket
         Loaded: loaded (/usr/lib/systemd/system/pcscd.socket; enabled; preset: enabled)
         Active: active (listening) since Wed 2025-02-12 07:39:31 MST; 6h ago
       Triggers: ● pcscd.service
         Listen: /run/pcscd/pcscd.comm (Stream)
         CGroup: /system.slice/pcscd.socket
    
    Feb 12 07:39:31 hamilton4 systemd[1]: Listening on pcscd.socket - PC/SC Smart Card Daemon Activation Socket.
```

Already got the smart card daemon running. Plugged in CAC but CAC reader
not responding. Try a reboot.

Now CAC reader light comes on when CAC inserted.

DoD Cert [download site](https://public.cyber.mil/dod-certs/) changed.

Seems Windoze and Muc use executable installers.

From [military CAC](https://militarycac.com/linux.htm) webite, download
link is now: `https://militarycac.com/maccerts/AllCerts.zip`

Download and unzipped here: `~/build/dod-certs`

```fish
    $ ls
     AllCerts.zip            'DOD EMAIL CA-73.cer'   DoDRoot5.cer
    'DOD DERILITY CA-1.cer'  'DOD ID CA-59.cer'      DoDRoot6.cer
    'DOD DERILITY CA-3.cer'  'DOD ID CA-62.cer'     'DOD SW CA-60.cer'
    'DOD DERILITY CA-4.cer'  'DOD ID CA-63.cer'     'DOD SW CA-61.cer'
    'DOD EMAIL CA-59.cer'    'DOD ID CA-64.cer'     'DOD SW CA-66.cer'
    'DOD EMAIL CA-62.cer'    'DOD ID CA-65.cer'     'DOD SW CA-67.cer'
    'DOD EMAIL CA-63.cer'    'DOD ID CA-70.cer'     'DOD SW CA-68.cer'
    'DOD EMAIL CA-64.cer'    'DOD ID CA-71.cer'     'DOD SW CA-69.cer'
    'DOD EMAIL CA-65.cer'    'DOD ID CA-72.cer'     'DOD SW CA-74.cer'
    'DOD EMAIL CA-70.cer'    'DOD ID CA-73.cer'     'DOD SW CA-75.cer'
    'DOD EMAIL CA-71.cer'     DoDRoot3.cer          'DOD SW CA-76.cer'
    'DOD EMAIL CA-72.cer'     DoDRoot4.cer          'DOD SW CA-77.cer'
```

From militarycac website, the certs that need installing are

* DOD DERILITY CA-1
* DOD EMAIL CA-59,
* DOD EMAIL CA-62 through DOD EMAIL CA-65,
* DOD EMAIL 70 through 73,
* DOD ID CA-59,
* DOD ID CA-62 through DOD ID CA-65,
* DOD ID CA-70 through 73,
* DoD Root CA 3 through DoD Root CA 6,
* DOD SW CA-60 through DOD SW CA-61,
* DOD SW CA-66 through DOD SW CA-69, and
* DOD SW CA-74 through 77

A bit of thrashing...

I was able to manually install the `*.cer` into Firefox. I went ahead
to do the same for Brave when I find Brave just defers to what is
configured for the operating system.

## 2025-02-13:

Files ending in `.cer` are in the DER binary format. They need to be
converted to `.crt` files in the PEM format.

See godel2 notes on how to finish. After godel2 working, I need to
cleanup my mess on hamilton4.

## 2025-03-04:

When I ssh'ed into hamilton4, I had a message about a firmware update.
Was adviced to run the `$ fwupdmgr get-upgrades` cmd. What needed
updates was to a Secure-Boot blacklist. From the commandline:

```fish
    $ fwupdmgr get-upgrades
    $ fwupdmgr --help
    $ fwupdmgr upgrade
    $ fwupdmgr get-upgrades
```

The `fwupdmgr upgrade` asked me if I wanted to reboot. I said yes.

The second `fwupdmgr get-upgrades` said that there was no longer
anything to update, but asked if I wanted to send up a hardware report
to help hardware vendors. I said yes. Then it asked if I wanted to do
this automatically when the command runs, I said yes. After this, it was
the first time I was asked to authenticate with my password.

See same day how I did this using just the GUI on godel2.

## 2025-03-07:

Did my weekly Pop!OS apt upgrades and `apt` requested I do a `dpkg`
command.

```fish
    $ sudo apt update
    $ sudo apt full-upgrade        # failed
    $ sudo dpkg --configure -a
    $ sudo apt full-upgrade
```

## 2025-03-13:

Repeated rust installation and fish/nvim configuration changes done on
godel2 and noether2, except I did a complete install without modifying
my path.

```fish
    $ curl -f https://sh.rustup.rs | sh
    ...
    info: downloading component 'cargo'
    info: downloading component 'clippy'
    info: downloading component 'llvm-tools'
    info: downloading component 'rls'
    info: downloading component 'rust-analysis'
    info: downloading component 'rust-analyzer'
    info: downloading component 'rust-docs'
    info: downloading component 'rust-src'
    info: downloading component 'rust-std'
    info: downloading component 'rustc'
    ...
```

Then installed lldb which rust-lldb needs.

```fish
    $ sudo apt install lldb
    $ lldb --version
    lldb version 18.1.3
    $ rust-lldb
    lldb version 18.1.3
```

## 2025-04-23:

Current fish version bit prehistoric, version 3.7.1. 

```fish
   $ sudo apt autoremove
   $ sudo add-apt-repository ppa:fish-shell/release-4
   $ sudo apt full-upgrade
```

Then rebooted.

## 2025-06-23:

Getting a DVD burned, here are some commands thrown around. Will redo
a bit more systematically on noether2.

```fish
    $ sudo apt install dvd+rw-tools brasero genisoimage
    $ sudo apt install growisofs
    $ sudo apt install wodim
    $ sudo wodim -v dev=/dev/sr0 -data /home/grs/Downloads/ubuntu-22.04.5-desktop-amd64.iso    
```

For some reason, `/dev/sd0` on PopOS/Ubuntu is readonly. 

## 2025-11-14:

Enabled data control Wayland protocol.

```fish
$ echo 'export COSMIC_DATA_CONTROL_ENABLED=1' | sudo tee /etc/profile.d/data_control_cosmic.sh > /dev/null

```
Example of running only one subcommand of a pipe with elevated
privileges.

## 2025-12-01:

Here is the upgrade process I use on all my PoP!OS systems.

1. commandline: ``sudo apt update``
2. commandline: ``sudo apt upgrade``
3. commandline: ``sudo apt upgrade``
4. commandline: ``sudo apt autoremove``
5. COSMIC Store: "Check for updates" -> "Update All"

Usually #3 does nothing and #5 updates snaps, video card firmware, additional system updates.

A major release may require ``pop-upgrade release upgrade``, like
between major Ubuntu releases.

Running this command now yields

```
    $ sudo pop-upgrade release upgrade
    [sudo] password for grs:
    checking if pop-upgrade requires an update
    Current Release: 24.04
    Upgrading to: 26.04
    New version available: false
    no release available to upgrade to
```

Monitor the terminal for prompts requiring **Y** or **ENTER**.

## 2026-06-11:

Had to reinstall the Rust toolchain and rebuild tree-sitter
for Neovim due to tree-sitter changes.

Repeated what I did on hamilton4.

```fish
    $ sudo apt install libclang-dev
    $ rustup update
    $ cargo install tree-sitter-cli
```

## 2026-06-13:

Added passphrases to my two keys in my `~/.ssh/` directory.

```console
    $ ssh-keygen -p -f ~/.ssh/id_ed25519
    Key has comment 'grs@hamilton4'
    Enter new passphrase (empty for no passphrase):
    Enter same passphrase again:
    Your identification has been saved with the new passphrase.

    $ ssh-keygen -p -f ~/.ssh/id_ed25519_grscheller
    Key has comment 'geoffrey@scheller.com'
    Enter new passphrase (empty for no passphrase):
    Enter same passphrase again:
    Your identification has been saved with the new passphrase.
```

## 2026-06-28:

The "nightly" Neovim from PopOS COSMIC Store, v0.12.0-dev, is behind the
current stable release, v0.12.3. The COSMIC Store's FlatPak version is
v0.12.3, but a FlatPak is useless to me. I will extract the appImage of
version v0.12.3 release.

```fish
    # Download the AppImage
    $ curl -LO https://github.com/neovim/neovim/releases/latest/download/nvim-linux-x86_64.appimage
    $ chmod u+x nvim-linux-x86_64.appimage

    # Extract in place - produces squashfs-root/
    $ ./nvim-linux-x86_64.appimage --appimage-extract

    # Move to a permanent location
    $ sudo rm -rf /opt/nvim
    $ sudo mv squashfs-root /opt/nvim

    # Symlink the entry point onto PATH
    $ sudo ln -sf /opt/nvim/AppRun /usr/local/bin/nvim

    # Clean up the downloaded file
    $ rm nvim-linux-x86_64.appimage
```

## 2026-08-04:

Lux, a luxurious package manager for Lua, see the
[lumen-oss/lux](https://github.com/lumen-oss/lux)
GitHub page.

### Installing Lux

I will use cargo-binstall to install a prebuilt binary.

```console

    $ rustup update
    $ cargo install cargo-binstall
    $ cargo binstall lux-cli
    $ lx --version
    lux-cli 0.40.1
```

From crates.io we have three compatible tools:

- [cargo-binstall](https://crates.io/crates/cargo-binstall)
- [cargo-update](https://crates.io/crates/cargo-update)
- [cargo-run-bin](https://crates.io/crates/cargo-run-bin)

```console
    $ cargo binstall cargo-update
    $ cargo binstall cargo-run-bin
```

Update everything,

```console
    $ cargo install-update -a
        Polling registry 'https://index.crates.io/'.....

    Package          Installed  Latest    Needs update
    tree-sitter-cli  v0.26.9    v0.26.11  Yes
    cargo-binstall   v1.21.1    v1.21.1   No
    cargo-run-bin    v1.7.5     v1.7.5    No
    cargo-update     v22.1.1    v22.1.1   No
    lux-cli          v0.40.1    v0.40.1   No

    Updating tree-sitter-cli
     INFO resolve: Resolving package: 'tree-sitter-cli@=0.26.11'
     WARN The package tree-sitter-cli v0.26.11 (x86_64-unknown-linux-gnu) has been downloaded from github.com
     INFO This will install the following binaries:
     INFO   - tree-sitter => /home/grs/.cargo/bin/tree-sitter
     INFO Installing binaries...
     INFO Done in 5.086512733s


    Updated 1 package.
    Overall updated 1 package: tree-sitter-cli.
```

## 2026-08-22:

Preparing to replace pyenv with uv.

Using pyenv would be problematic on Windows 11, especially since I have
Neovim running natively on Windows. I need a working Python on Windows
to finish my Neovim configuration files port to get hererocks to build.

Decided to replace pyenv with uv on Linux too to maintain as much
compatibility as possible between my software development environments.

```console
    $ curl -LsSf https://astral.sh/uv/install.sh | sh
```

## 2026-11-14:

The `/var/` file system got filled up. Pop!OS was failing to upgrade.

Here is how I cleared up space,

```console
    $ df -h
    Filesystem      Size  Used Avail Use% Mounted on
    tmpfs           1.6G  2.3M  1.6G   1% /run
    efivarfs        374K  131K  239K  36% /sys/firmware/efi/efivars
    /dev/nvme0n1p3   98G   18G   76G  19% /
    tmpfs           7.7G  172K  7.7G   1% /dev/shm
    tmpfs           5.0M     0  5.0M   0% /run/lock
    /dev/nvme0n1p1  2.0G  308M  1.7G  16% /boot/efi
    /dev/nvme0n1p4  353G   43G  293G  13% /home
    /dev/nvme1n1p1   27G   26G     0 100% /var
    tmpfs           1.6G  124K  1.6G   1% /run/user/1000

    $ sudo apt-get clean
    [sudo] password for grs:

    $ df -h
    Filesystem      Size  Used Avail Use% Mounted on
    tmpfs           1.6G  2.3M  1.6G   1% /run
    efivarfs        374K  131K  239K  36% /sys/firmware/efi/efivars
    /dev/nvme0n1p3   98G   18G   76G  19% /
    tmpfs           7.7G  172K  7.7G   1% /dev/shm
    tmpfs           5.0M     0  5.0M   0% /run/lock
    /dev/nvme0n1p1  2.0G  308M  1.7G  16% /boot/efi
    /dev/nvme0n1p4  353G   43G  293G  13% /home
    /dev/nvme1n1p1   27G  1.5G   24G   6% /var
    tmpfs           1.6G  120K  1.6G   1% /run/user/1000

    $ sudo journalctl --vacuum-size=200M
    Deleted archived journal /var/log/journal/691a84813a45e31176b6a74c674be0a6/system@5d6c752c6728489cbe3e56551e3873a0-0000000000372a7d-00065cdd0a10e946.journal (3.6M).
    Deleted archived journal /var/log/journal/691a84813a45e31176b6a74c674be0a6/system@5d6c752c6728489cbe3e56551e3873a0-0000000000372b7e-00065cdd0a804332.journal (6.4M).
    Deleted archived journal /var/log/journal/691a84813a45e31176b6a74c674be0a6/user-1000@5d6c752c6728489cbe3e56551e3873a0-0000000000372bd7-00065cdd0c67d7c3.journal (4.2M).
    ...
    Deleted archived journal /var/log/journal/691a84813a45e31176b6a74c674be0a6/user-1000@52555848e6e94e33941b5cce9eb3e229-0000000000399818-00065f547e0bf37b.journal (4.5M).
    Vacuuming done, freed 327.9M of archived journals from /var/log/journal/691a84813a45e31176b6a74c674be0a6.
    Vacuuming done, freed 0B of archived journals from /run/log/journal.
    Vacuuming done, freed 0B of archived journals from /var/log/journal.

    $ df -h /var
    Filesystem      Size  Used Avail Use% Mounted on
    /dev/nvme1n1p1   27G  1.1G   25G   5% /var
```

Then I finished with the upgrade,

```console
    $ df -h /var
    Filesystem      Size  Used Avail Use% Mounted on
    /dev/nvme1n1p1   27G  2.9G   23G  12% /var
```

### 2026-11-14:

Installed Neovim 0.12.6 release. Had to use the AppImage method.

https://github.com/neovim/neovim/releases/tag/v0.12.6/download

### 2026-12-24:

I had a Neovim problem after updating my plugins with lazy.nvim.
I saw some sort of Treesitter error during the update, I was using
Neovim 0.12.6 but after upgrading to Neovim 0.13.0 the problem was
still there. When I press `:` Noice launches and I immediately get
this error message:

```
    ...nvim//share/nvim/runtime/lua/vim/treesitter/quary.lua: 396 Query
    error at 4:3, Impossible pattern! name: (command_name) @_name
```

Claude Opus 5.6 identified the fix.

```console
    $ tree-sitter --version
    tree-sitter 0.26.11
    $ nvim --headless "+lua require('nvim-treesitter').update():wait(300000)" +qa
```

Future fix was updating the lazy.nvim treesitter spec done on 2026-12-26.

Installed Neovim v0.13.0 from AppImage. See 2026-06-28.
