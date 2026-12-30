# System Admin Log: geoffrey

## Purpose

Windows 11 software development laptop, configured to work as much like
my Pop!OS systems as is practical. Neovim and the toolchains run
natively. MSYS2 is used for POSIX shells and to run my dotfile install
scripts.

The Ubuntu WSL instance on this machine is administered as a separate
system, `geoffrey-wsl`, and has its own log.

## About the entries before 2026-12-30

This log was started on 2026-12-30. Everything in the "Reconstructed
history" section was put together on that day, by Claude, from past chats
and the Git history of my dotfile repos. It was not written at the time.

How each date is known:

* [output]   terminal output, or a file timestamp shown in it
* [git]      a commit date in one of my dotfile repos
* [chat]     what was said in a chat, or a chat's date
* [inferred] worked out from the order of events, so approximate

## System specs

* Dell Inspiron 7591 2-in-1, same model as hamilton4
* Intel i7-10510U, NVIDIA GeForce MX250 (taken from hamilton4, not
  checked on this machine)
* C: is 460 GB, with Intel Optane memory [output]
* Windows 11, preinstalled OEM license, edition not confirmed
* Windows user `grsch`, home `C:\Users\grsch`

## Reconstructed history

### 2026-07-16: Wiped a Dell Inspiron [chat]

Reset a used Dell Inspiron 15 7000 2-in-1 with Dell SupportAssist OS
Recovery, started from the F12 One Time Boot Menu. The chat never names
the machine. It is probably this one.

### 2026-08-10: Windows installed or upgraded [output]

`C:\Users` and `C:\Windows.old` both date from this morning. A
`Windows.old` directory means Windows was installed over an earlier
Windows. What was run is not recorded.

Setup asked for an email address. That tied the machine to a Microsoft
account, with effects found on 2026-08-22.

### 2026-08-11: MSYS2 [output]

`C:\msys64` dates from this afternoon. No record of the install itself.
By 2026-08-17 it had fish as login shell, set in `/etc/passwd`, and the
UCRT64 build of git.

### 2026-08-13: SSH key added to GitHub [output]

Key `id_ed25519_grscheller_win`, used for both login and commit signing.

    SHA256:tlLPyT6Gqnrn3TkTtsuj6rjbk85nle+uuIzCu9S3dM0

### 2026-08-17: One home directory, one SSH [output]

Made MSYS2 use the Windows home directory:

* `/etc/nsswitch.conf`: set `db_home: windows`
* `/etc/passwd`: changed my home to `/c/Users/grsch`. This file
  overrides `nsswitch.conf`, so the first change alone did nothing.

Then moved to the native Windows OpenSSH everywhere, because MSYS2's ssh
cannot talk to the Windows ssh-agent:

* moved the key and SSH config to `C:\Users\grsch\.ssh`
* changed the key's passphrase
* set the `ssh-agent` service to start automatically
* removed the MSYS2 `openssh` package

From an elevated PowerShell:

```powershell
    Get-Service ssh-agent | Set-Service -StartupType Automatic
    Start-Service ssh-agent
```

From a regular one:

```powershell
    ssh-add $HOME\.ssh\id_ed25519_grscheller_win
```

GitHub login still worked without a passphrase after a reboot.

### 2026-08-18: Neovim 0.12.4 [output]

Installed from `nvim-win64.msi`, downloaded from the GitHub release page.
The release had no signature or checksum to verify.

### 2026-08-20: Git, GCC, Clang and Rust [output]

Replaced the MSYS2 git with Git for Windows 2.55.0.3 (day [inferred]):

```powershell
    winget install --id Git.Git -e --source winget
```

Chose the GNU toolchain over Microsoft's, to avoid the Visual Studio
license and to stay close to Linux.

* WinLibs GCC 14.2.0 + LLVM 19.1.7 (x86_64, posix, seh, UCRT, r3)
  extracted to `C:\mingw64`. Last WinLibs series to bundle LLVM.
* Added `C:\mingw64\bin` to my user PATH
* rustup, host triple `x86_64-pc-windows-gnu`, rustc 1.98.0
* Test program compiled, linked and ran

Next step was `cargo install --locked tree-sitter-cli`. Its result was
not recorded.

### 2026-08-21 or 22: Smart App Control turned off [inferred]

Windows began blocking `nvim.exe` with "An Application Control policy has
blocked this file". Smart App Control had started enforcing, and Neovim
is unsigned. It has no way to allow a single program, so I turned it off
in the Windows Security settings. Checked:

```powershell
    Get-ItemProperty 'HKLM:\SYSTEM\CurrentControlSet\Control\CI\Policy' -Name VerifiedAndReputablePolicyState
```

This went from 1 (enforced) to 0 (off).

### 2026-08-22: BitLocker decryption [output]

Found that C: was encrypted, which I had not asked for, and that OneDrive
was signed in to a Microsoft account I had not meant to create. Desktop,
Documents and Pictures were redirected into OneDrive.

Saved the recovery key off the machine, then from an elevated PowerShell:

```powershell
    Disable-BitLocker -MountPoint C:
```

Finished as `FullyDecrypted` with no key protectors left. OneDrive was
left for later.

### 2026-08-22 to 24: Python, Node, utilities [inferred]

With winget:

* uv 0.12.5, then `uv python install --default 3.14` (Python 3.14.7)
* Node LTS 24.19.0
* ripgrep 15.2.0, fd 10.4.2
* 7-Zip was already installed, but had to be added to PATH by hand

Upgraded Neovim to 0.12.5. Made all four dotfile repos installable on
Windows, 2026-08-24 [git].

Turned off in the Neovim config on Windows [git]:

* Neorg, because lazy.nvim could not run the luarocks it had built
* the fourmolu and cljfmt formatters

### 2026-08-30 to 31: Shell and Git fixes [git]

* fish is no longer the MSYS2 login shell. Bash is, and it starts fish.
* Git kept asking for the key's passphrase, because Git for Windows was
  using its own bundled ssh. Fixed with a Windows-only Git setting:

```gitconfig
    [core]
        sshCommand = C:/Windows/System32/OpenSSH/ssh.exe
```

### 2026-09-02: Java [output]

* Temurin JDK 25.0.4.1, installed with winget
* Temurin JDK 21.0.12.1, from the zip file, renamed to
  `jdk-21.0.12.1-hotspot` to match

My fish function `jdk_version` switches between them.

### 2026-09-03 to 06: PowerShell 7 and fonts [inferred]

* PowerShell 7.6.5 with winget. Windows PowerShell 5.1 is still there.
* FiraMono Nerd Font in Windows Terminal and mintty. For mintty it had to
  be set in `~/.minttyrc`, committed 2026-09-06 [git].

### Mid September 2026: Smart card reader [inferred]

A USB-A reader (SCR3310) was detected only some of the time. Set the
Smart Card service (`SCardSvr`) to start automatically, which did not fix
it. Replaced it with a USB-C reader, which works.

### Mid September 2026: Removed OEM software [inferred]

Saved the list of installed software first, then removed:

* SmartByte and Dell Mobile Connect, including their drivers
* Waves MaxxAudio, Dell Cinema apps, Dropbox and Netflix promotions
* Skype and Mixed Reality Portal (removal not confirmed by output)

Kept the hardware support software, the Dell update tools and the DoD
root certificates. Upgraded the rest with `winget upgrade --all`.

### 2026-09-17: PowerShell profile [chat]

Drafted a PowerShell 7 profile. Its `PS7` prompt was in use by December.
At this point `$PROFILE` was still inside the OneDrive folder.

### 2026-12-28: Neovim upgrade [output]

Replaced `C:\Program Files\Neovim` with the contents of the latest
`nvim-win64.zip`. The version was 0.12.5 before; the new one was not
recorded. The original install was an MSI, so Windows may still list the
old version as installed.

### 2026-12-28: WSL [output]

From an elevated PowerShell:

```powershell
    wsl --install
```

After a reboot no Linux distribution was installed, so:

```powershell
    wsl --install -d Ubuntu-24.04
```

Continued in the `geoffrey-wsl` log.

### 2026-12-29: Git signing keys [output]

Each of my systems now has its own signing key. This one kept the key it
had. Pulled `misc-dotfiles` and ran `bin/miscInstall`, and commits from
hamilton4, godel2 and geoffrey-wsl all verify here.

## 2026-12-30:

Started this log.

Still to check:

* Windows edition, and the date it was installed
* whether `grsch` is a local or a Microsoft account
* whether C: is still unencrypted
* whether OneDrive still holds Desktop, Documents and Pictures
* which Neovim version is installed, and what Windows has registered
* details of the scheduled task that switches between Ethernet and Wi-Fi
