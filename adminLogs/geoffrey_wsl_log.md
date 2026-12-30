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

This Plan 9 "network" file system is one way for geoffrey-wsl to
exchange files with the host OS geoffrey. At this point I am not
sure if any sort of file type conversions is going on.

Windows has no way of interpreting the containerized ext4 based
filesystems exposed as files on geoffrey, but while WSL is running
the Plan 9 file sharing goes both ways.

From Windows:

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

### 2026-12-30:

From now on I will write from the point-of-view of the containerized OS
geoffrey-wsl.

WSL, at least under Ubuntu, uses ext4 file systems and mounts
the host NTFS file systems as Plan 9 network file systems. This
was initially very confusing to me. I just assumed it used the
same home directory the grsch Windows login does on geoffrey.
Thank God it does not.

The `$HOME` directory on geoffrey-wsl is `/home/grs` where any
good POSIX system should put it.
