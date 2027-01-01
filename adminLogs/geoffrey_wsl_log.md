# System Admin Log: geoffrey-wsl

## Purpose

Setting up WSL on my geoffrey Windows system as it own
separate Ubuntu-24.04 based OS. It would had been Fedora
if I still interacted with RedHat based systems. I choose
Ubuntu-24.04 LTS because it is the upstream of my Pop!OS
systems godel2 and hamilton4.

### 2026-12-28:

From Windows, here is the initial WSL install from geoffrey.

From an elevated PowerShell:

```powershell
    wsl --install
```

After a reboot no Linux distribution was installed, so:

```powershell
    wsl --install -d Ubuntu-24.04
```

During the setup procedure, I created a user grs for geoffrey-wsl.

WSL can be accessed from the start menu under "WSL System"
icon. It launches in a Windows Terminal. From PS running in
a Windows Terminal, `wsl --cd '~'` seems to do the same thing.
Just using `wsl` leaves you in the "same" Windows directory
which WSL was launched from. Actually you are in the Plan 9
network directory corresponding to the Windows directory wsl
launched from.

This Plan 9 "network" shares content raw, byte-for-byte. Only
permissions, ownership and file names are translated. While WSL is
running, the Plan 9 file sharing goes both ways. From Windows:

```console
    PS7 C:\Users\grsch\devel\scheller-linux-archive> ls \\wsl.localhost\Ubuntu-24.04\home\grs\bin

        Directory: \\wsl.localhost\Ubuntu-24.04\home\grs\bin

    Mode                 LastWriteTime         Length Name
    ----                 -------------         ------ ----
    -----          12/28/2026 10:11 PM            458 chkcolor
    -----          12/28/2026 10:11 PM            791 monitor
    -----          12/28/2026 11:05 PM           3720 myCalc
    -----          12/28/2026 10:11 PM            442 spin
```

From WSL:

```console
    [grs@geoffrey: ~/devel/scheller-linux-archive/adminLogs] (master  =)
    $ ls /mnt/c/Users/grsch/bin/
    chkcolor  monitor  myCalc  spin
```

Two separate filesystems are in play:

- `/home/grs` is the Linux home directory, on WSL's own disk
- `/mnt/c/Users/grsch` is the Windows home directory

### 2026-12-28:

From now on I will write from the point-of-view of the containerized OS
geoffrey-wsl. This log was actually created on 2026-12-30. Everything
dated before that is a reconstruction.

WSL, at least under Ubuntu, uses ext4 file systems and mounts
the host NTFS file systems as Plan 9 network file systems. This
was initially very confusing to me. I just assumed it used the
same home directory the grsch Windows login does on geoffrey.
Thank God it does not.

The `$HOME` directory on geoffrey-wsl is `/home/grs` where any
good POSIX system should put it.

### 2026-12-28:

Installed Fish `4.10.0`. Ubuntu 24.04 only has fish 3.7.0, so I used
the fish project's PPA.

```bash
    sudo apt update
    sudo apt install software-properties-common
    sudo add-apt-repository ppa:fish-shell/release-4
    sudo apt update
    apt-cache policy fish
    sudo apt install fish
```

### 2026-12-28: SSH key and Git

Made a new key for this system, used for both GitHub login and commit
signing. Each of my systems now has its own.

```bash
    ssh-keygen -t ed25519 -C "grs@geoffrey-wsl"
```

    SHA256:8bSf3w/Zz3rGm6MyRgR1PrhuV4sKg0PMEUwsUY1AVYk

* Added it to GitHub as both an authentication and a signing key
* Added it to `allowed_signers` in `misc-dotfiles`
* Cloned `misc-dotfiles` and `fish-dotfiles` into `~/devel/dotfiles`
  and installed both
* Pushed a test commit, `8efdf20`, which GitHub shows as Verified

No ssh-agent runs by default. To type the passphrase only once in a
session, from fish:

```fish
    eval (ssh-agent -c)
    ssh-add
```

### 2026-12-30:

Started this log. Above entries reconstructed.

#### Fish as login shell

```fish
    chsh -s /usr/bin/fish
```

#### C toolchain and locale

Brought Ubuntu up to date first. The locale is the one my Fish
configuration sets, which Ubuntu's WSL image does not include.

```fish
    sudo apt update
    sudo apt full-upgrade
    sudo apt install build-essential curl
    sudo locale-gen en_US.UTF-8
```

#### Rust

Installed Rust 1.101.0. My Fish configuration already adds
`~/.cargo/bin` to `$PATH`, so rustup was told not to.

```fish
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path
```

#### Kept the Windows PATH out of WSL

WSL adds the Windows `PATH` to its own. Typing `npm` would have run the
Windows version.

```fish
    printf '\n[interop]\nappendWindowsPath=false\n' | sudo tee -a /etc/wsl.conf
```

Takes effect after running `wsl --shutdown` from PowerShell. Just
exiting WSL is not enough.

#### Tools from Cargo

`cargo binstall` downloads prebuilt programs instead of compiling them.

```fish
    cargo install cargo-binstall
    cargo binstall tree-sitter-cli
    cargo binstall fd-find
    cargo binstall cargo-update
```

* tree-sitter 0.27.3, needed to build the treesitter parsers
* fd 10.5.2, since Ubuntu's own package names the command `fdfind`
* cargo-update, which keeps all of these up to date:

```fish
    cargo install-update -a
```

### 2026-12-31:

#### SSH agent

My Fish configuration now starts one ssh-agent and shares it between all
WSL sessions, see `conf.d/60-ssh-agent.fish` in `fish-dotfiles`. With
`AddKeysToAgent yes` in `~/.ssh/config`, now in `misc-dotfiles`, the
passphrase is typed once and remembered until WSL shuts down.

#### Neovim 0.13.0

Installed what my Neovim config needs, then Neovim 0.13.0 from its
extracted AppImage, the same way as on hamilton4.

```fish
    sudo apt install nodejs npm python3-venv unzip cmake ripgrep
    sudo apt install wl-clipboard libreadline-dev
    cd /tmp
    curl -LO https://github.com/neovim/neovim/releases/latest/download/nvim-linux-x86_64.appimage
    chmod u+x nvim-linux-x86_64.appimage
    ./nvim-linux-x86_64.appimage --appimage-extract
    sudo mv squashfs-root /opt/nvim
    sudo ln -sf /opt/nvim/AppRun /usr/local/bin/nvim
    rm nvim-linux-x86_64.appimage
    nvim --version
```

Neorg failed with "module 'lua-utils' not found". lazy.nvim 11.17.6
crashes reading the `pkg.json` file in nvim-dap-view, and then does not
install what Neorg needs. Fixed in `nvim-dotfiles` by having lazy.nvim
ignore those files. It had also saved an empty list, which had to be
deleted with Neovim closed:

```fish
    rm ~/.local/state/nvim/lazy/pkg-cache.lua
```

`libreadline-dev` is needed for lazy.nvim to build its own Lua and
LuaRocks.

```fish
    sudo apt install libreadline-dev
```

Noted that when Neovim is running in a Windows terminal, in both WSL and
Windows, that wl-clipboard seems to integrate well with Neovim
`<Space>y` and `<space>p` keymappings and Windows `<c-c>` and `<c-v>`.

My `<c-v>` visual mode mapping in Neovim does not work because
Windows Terminal, a Windows GUI program, hijacks it for paste. The
keymap does work under MSYS2 which runs `cmd.exe`. The standard
workaround for this is `<c-q>` which does the same thing.
