# ⚙  .files
my system configuration.

## Back Up
1. empty trash; consider dumping Steam and Wine games.
2. export bookmarks and settings from Firefox and Chromium. some are encrypted with a key in the GNOME keyring, so a copied profile can't show them if the keyring doesn't carry over.
    - tabs: [Linear Tabs](chrome-extension://ooceenghpgkcgpgaahjnmphfdpcpkkgm/opts.html)
    - bookmarks: chrome://bookmarks → Export bookmarks.
    - passwords: about://password-manager/settings → Export passwords.
    - payment methods: about://settings/payments.
    - addresses: about://settings/addresses.
3. unsaved editor files in Code/ium, Sublime Text, and DeaDBeeF.
4. back up packages and verify contents.
5. check Grub options.
6. take screenshot of launcher.
7. copy files to two disks: `cd / && tarpipe /media/user/disk/home home`.
8. backup with rsync too: `backup.ts`.
9. download the latest [Debian stable release](https://cdimage.debian.org/images/release/current/amd64/iso-dvd/) and check `md5sum *.iso`.
10. copy to USB thumbdrive (not SD Card):  `time sudo sh -c 'cat debian-13.8.0-amd64-DVD-1.iso > /dev/sdX'`. use `gnome-disks` to unmount any preexisting partitions.
11. review [the release notes](https://www.debian.org/releases/stable/release-notes/).

## Install

### Debian Installer

![disk partition configuration](partman_choose_partition_0.png)

### Restore

1. disable suspend on AC and file indexing:

```bash
gsettings get org.gnome.settings-daemon.plugins.power sleep-inactive-ac-type &&
gsettings set org.gnome.settings-daemon.plugins.power sleep-inactive-ac-type nothing

# disable file indexer.
ps -eF|grep localsearch
systemctl --user list-unit-files | grep localsearch
systemctl --user mask localsearch-3.service localsearch-control-3.service localsearch-writeback-3.service
systemctl --user list-unit-files | grep localsearch
localsearch reset --filesystem --rss
ps -eF|grep localsearch
gsettings get org.freedesktop.Tracker3.Miner.Files enable-monitors && gsettings set org.freedesktop.Tracker3.Miner.Files enable-monitors false
gsettings get org.freedesktop.Tracker3.Miner.Files crawling-interval && gsettings set org.freedesktop.Tracker3.Miner.Files crawling-interval -2
```

2. update groups. the input group is needed for joystick access.

```bash
su -c '/sbin/usermod -aG sudo user' && echo ok
su -c '/sbin/usermod -aG input user' && echo ok
```

this requires a reboot not just a logout.

3. `sudo apt install pigz vim`.
4. decompress backup:
   `time tar --extract --file=/media/user/disk/home-2016-01-01-00-00-00-000000000.tar.gz --use-compress-program=pigz && echo ok`.
5. Load GNOME settings from [`gnome.ini`](gnome.ini):
   `dconf load / < ~/work/oidoid/dotfiles/gnome.ini && echo ok`.

### APT

the installer leaves `contrib` and `non-free` off. Wine and MakeMKV need them:

```bash
sudo sed --in-place '/^deb/s/ main non-free-firmware/ main contrib non-free non-free-firmware/' /etc/apt/sources.list &&
sudo apt update &&
sudo apt upgrade &&
sudo apt dist-upgrade &&
sudo apt install \
  btrfs-progs build-essential chromium command-not-found curl diffpdf \
  docker-buildx docker-cli docker.io firmware-linux flac flatpak fontforge git \
  gnome-power-manager gnome-screenshot gnome-shell-extension-prefs gthumb htop \
  imagemagick jstest-gtk libimage-exiftool-perl libnotify-bin libsecret-tools \
  lm-sensors lshw meld mpv obs-studio picard pigz potrace pv rsync tokei \
  ttf-bitstream-vera vim webp whois wl-clipboard xdotool xvfb zoxide &&
sudo usermod --append --groups=docker user &&
# don't start Docker at boot. to use it: `sudo systemctl start docker`.
sudo systemctl disable containerd.service docker.service docker.socket
```

sometimes i'll also install:

```bash
sudo apt install \
  blender colordiff csvtool dvdbackup entr mesa-utils moreutils nmap opus-tools \
  sg3-utils sox sqlitebrowser tmux wmctrl
```

### Backports Kernel

always install the backports kernel, then reboot. upgrades follow backports after that:

```bash
sudo tee /etc/apt/sources.list.d/debian-backports.sources >/dev/null <<'EOF' &&
Types: deb
URIs: http://deb.debian.org/debian
Suites: trixie-backports
Components: main contrib non-free non-free-firmware
Signed-By: /usr/share/keyrings/debian-archive-keyring.gpg
EOF
sudo apt update &&
sudo apt install -t trixie-backports linux-image-amd64 linux-headers-amd64
```

### Git

```bash
sudo apt install libsecret-1-0 libsecret-1-dev gnome-keyring
cd /usr/share/doc/git/contrib/credential/libsecret
sudo make
```

### Manual Downloads

- [Aseprite](https://www.aseprite.org)
- [bat](https://github.com/sharkdp/bat/releases)
- [Bun](https://github.com/oven-sh/bun/releases)
- [DeaDBeeF](http://deadbeef.sourceforge.net/download.html)
- [Delta](https://github.com/dandavison/delta/releases)
- [Difftastic](https://github.com/Wilfred/difftastic/releases)
- [dua](https://github.com/Byron/dua-cli/releases)
- [eza](http://github.com/eza-community/eza/releases)
- [fd](https://github.com/sharkdp/fd/releases)
- [fzf](https://github.com/junegunn/fzf/releases)
- [Ghostty](https://ghostty.org/docs/install/binary#universal-appimage)
- [GitHub CLI](https://github.com/cli/cli/releases)
- [Go](https://go.dev/dl/)
- [Hex](https://anoma.ly/hex/)
- [ripgrep](https://github.com/BurntSushi/ripgrep/releases)
- [scrcpy](https://github.com/Genymobile/scrcpy/releases)
- [witr](https://github.com/pranshuparmar/witr/releases)
- [Visual Studio Code Insiders](https://code.visualstudio.com/insiders)
- [yt-dlp](https://github.com/yt-dlp/yt-dlp/releases)


### Claude

```bash
base=https://downloads.claude.ai/claude-code-releases
ver="$(curl --fail --silent --show-error --location "$base/latest")"
plat=linux-x64
dir=~/.local/share/claude/versions

mkdir --parents ~/.local/bin "$dir" &&
curl --fail --silent --show-error --location --output "$dir/$ver" "$base/$ver/$plat/claude" &&
chmod +x "$dir/$ver" &&
ln --symbolic --force "$dir/$ver" ~/.local/bin/claude
```

### Claude Desktop

```bash
sudo curl \
  --fail \
  --silent \
  --show-error \
  --location \
  --output /usr/share/keyrings/claude-desktop-archive-keyring.asc \
  https://downloads.claude.ai/claude-desktop/key.asc &&
echo "deb [arch=amd64,arm64 signed-by=/usr/share/keyrings/claude-desktop-archive-keyring.asc] https://downloads.claude.ai/claude-desktop/apt/stable stable main" |
sudo tee /etc/apt/sources.list.d/claude-desktop.list &&
sudo apt update &&
sudo apt install claude-desktop
```


### GNOME Extensions

- [Hide Top Bar](https://extensions.gnome.org/extension/545/hide-top-bar/)
- [Tiling Assistant](https://extensions.gnome.org/extension/3733/tiling-assistant/)

### Keybindings

press `fn + esc` to invert the function keys.

### Inputs

PS mode (MSB LED) works well. i remapped axes and then calibrated with `jstest-gtk` then persisted the state with `sudo jscal-store /dev/input/js0`.

### Disable Evolution

```bash
systemctl --user mask --now \
  evolution-addressbook-factory.service \
  evolution-calendar-factory.service \
  evolution-source-registry.service \
  evolution-user-prompter.service
systemctl --user list-unit-files 'evolution-*.service'
```

### Misc

- symlink `etc/` files.

### Flatpak

```bash
flatpak remote-add flathub https://flathub.org/repo/flathub.flatpakrepo
flatpak install \
  com.calibre_ebook.calibre \
  com.github.AmatCoder.mednaffe \
  com.github.johnfactotum.Foliate \
  com.usebottles.bottles \
  org.gimp.GIMP \
  org.kde.krita
```

### Exact Audio Copy

```bash
# Select the default prefix and install just dotnet20 without the service packs.
WINEARCH=win64 WINEPREFIX="$HOME/bin/eac" winetricks
WINEARCH=win64 WINEPREFIX="$HOME/bin/eac" wine ~/dl/eac-1.6.exe
```

the program settings are not easily isolated. they're smattered across the
Windows registry and elsewhere, unfortunately. additionally, some are CD drive
specific.

### Sublime Text 4

```bash
wget -qO - https://download.sublimetext.com/sublimehq-pub.gpg |
sudo tee /etc/apt/keyrings/sublimehq-pub.asc > /dev/null
echo -e 'Types: deb\nURIs: https://download.sublimetext.com/\nSuites: apt/stable/\nSigned-By: /etc/apt/keyrings/sublimehq-pub.asc' |
sudo tee /etc/apt/sources.list.d/sublime-text.sources
sudo apt update &&
sudo apt install sublime-text
# register.
```

### Visual Studio Code

```bash
code \
  --install-extension golang.go \
  --install-extension slevesque.shader \
  --install-extension streetsidesoftware.code-spell-checker \
  --install-extension stylelint.vscode-stylelint
```

### Chromium

- set about://flags/#force-color-profile to sRGB.
- disable cache in the DevTools network tab.

#### about://settings/appearance

- disable Show home button.

#### about://settings/downloads

- set Location to `$HOME/desk`.

#### about://settings/privacy

- enable Third-party cookies → Send a "Do Not Track" request with your
  browsing traffic.

#### about://settings/payments

- enable Payments → Save and fill payment methods.
- disable Payments → Card benefits.

#### about://password-manager/settings

import passwords.

#### about://settings/addresses

- enable Save and fill addresses.

#### about://settings

- check On startup → Continue where you left off.
- make Chromium the default.

#### about://extensions

- [bandaid](https://github.com/oidoid/bandaid)
- [Linear Tabs](https://chromewebstore.google.com/detail/linear-tabs/ooceenghpgkcgpgaahjnmphfdpcpkkgm)
- [uBO Lite](https://github.com/uBlockOrigin/uBOL-home/)

### lm_sensors

attempt most and automatically to modules:

```bash
sudo sensors-detect &&
sensors -u
```

### DeaDBeeF

1. install the [Headerbar for GTK3 UI plugin](https://deadbeef.sourceforge.io/plugins.html): copy `ddb_misc_headerbar_GTK3.so` to `~/.local/lib/deadbeef/`.
2. enable GTK3 theme.
3. enable media library, add `~/audio`, and set the view to Folders.
4. hide the status bar.
5. rename track number column to "#", change type to Custom, and set format to ` %discnumber%-%tracknumber%`.
6. in the Headerbar plugin's settings, enable "Show playback options (shuffle/repeat) button" and "Show new popover menu instead of traditional context menu on hamburger button".

### Picard

settings live in `~/.config/MusicBrainz/Picard.ini`. don't link it here: a
MusicBrainz login would be saved in it too. what differs from the defaults:

1. User Interface: uncheck "Use builtin search rather than looking in browser" and "Show a confirmation dialog when saving files". check "Use advanced query syntax".
2. Metadata: check "Translate artist names to these locales where possible".
3. Tags › ID3: uncheck "Also include ID3v1 tags in the files".
4. Cover Art: check "Save cover images as separate files" and "Always use the primary image type as the file name for non-front images". enable the Local and Amazon providers. in Cover Art Archive, take every type but raw/unedited and watermark.
5. File Naming: check "Rename files when saving" and "Move files when saving", with `.` as the destination directory and this script:

   ```text
   $truncate($if2(%albumartist%,%artist%),143)/$truncate($if($if2(%originaldate%,%date%),$left($if2(%originaldate%,%date%),4) )%album%,143)$if(%discsubtitle%,/$truncate(%discsubtitle%,143))/$truncate($if($gt(%totaldiscs%,1),$if($gt(%totaldiscs%,9),$num(%discnumber%,2),$num(%discnumber%,1))-,)$if($ne(%tracknumber%,),$if($gt(%totaltracks%,99),$num(%tracknumber%,3),$if($gt(%totaltracks%,9),$num(%tracknumber%,2),$num(%tracknumber%,1))),) %title%,138)
   ```

6. Advanced › Matching: set "Minimal similarity for cluster lookups" to 80%.

### Hex

Hex makes its own launcher and icon on first start. set the shortcuts, then
approve them when GNOME asks:

```bash
hex settings set dictation_hotkey super+space
hex settings set paste_last_hotkey super+shift+space
hex settings set capture.hotkey super+alt+space # annotate.
hex settings set release_microphone_while_idle on # open the mic only to dictate.
hex labs on gnome-annotate # allow drawing in annotate.
hex labs on gnome-clipboard-restore # put the old clipboard back after a paste.
hex launch-at-login on
```

### Compare Previously Installed Packages

```bash
alias strip='sed -r "1,5 d; s%^(ii|rc)\s+([^ ]+).*%\2%"' &&
meld <(strip dpkg.text|sort) <(dpkg --list|strip|sort)
```

### Wine

sometimes i'll install:

```bash
sudo apt install wine winetricks winbind &&
sudo dpkg --add-architecture i386 &&
sudo apt update && sudo apt install wine32
WINEPREFIX="$HOME/bin/eac" winetricks ole32 comdlg32
```

### MakeMKV

1. [download the latest](https://forum.makemkv.com/forum/viewtopic.php?f=3&t=224).
2. install dependencies:

```bash
sudo apt install \
  libaacs-dev libaacs0 libbdplus-dev libbdplus0 libbluray-bdj libbluray-dev \
  libbluray2
```

3. install ffmpeg dependencies:

```bash
sudo apt install libfdk-aac-dev nasm yasm
```

4. follow the directions to install ffmpeg with libfdk-aac support to a temporary directory.
5. follow the forum directions including installing the dependencies they specify (i couldn't get a prefix install to work).
6. register via the GUI.

if it doesn't work, you probably have the disc number wrong.

## Weekly Upgrade

```bash
sudo apt update &&
sudo apt upgrade &&
sudo apt autoremove &&
sudo fwupdmgr refresh; # exits non-zero when there's nothing new.
sudo fwupdmgr update;
flatpak upgrade
```

## Backup Disk Config

use an SSD, on a USB 3 port or faster (eg, `lsusb --tree | grep "Mass Storage"` and look for `10000M`).

1. find the disk, and replace `sdX` below with its name:
   `lsblk --output NAME,SIZE,MODEL,LABEL,MOUNTPOINTS`.
2. unmount it in Files, then encrypt and format it:

   ```bash
   sudo cryptsetup luksFormat --type=luks2 /dev/sdX &&
   sudo cryptsetup open /dev/sdX pack &&
   sudo mkfs.btrfs --label=pack /dev/mapper/pack &&
   sudo cryptsetup close pack && echo ok
   ```

3. save the encryption header to the laptop, and again whenever the password
   changes. if the disk's own copy is damaged, everything on it is lost without
   this one. `chown` it, since `backup.ts` copies all of home, and can't read
   root's files:

   ```bash
   cd ~/tmp/system-diagnostics &&
   sudo cryptsetup luksHeaderBackup /dev/sdX --header-backup-file=pack.luks &&
   sudo chown "$USER:$USER" pack.luks && echo ok
   ```

4. unplug the disk, plug it back in, and unlock it, then:

   ```bash
   sudo chown "$USER:$USER" /media/user/pack &&
   mkdir /media/user/pack/archive && echo ok
   ```

## Hardware

### Laptop

[Framework Laptop 13](https://frame.work/laptop13) DIY Edition (AMD Ryzen AI 300 Series), preordered 2025-05-01:

- AMD Ryzen AI 9 HX 370 (12 cores, 24 threads).
- AMD Radeon 890M integrated graphics.
- 96 GB DDR5-5600 (2 x 48 GB).
- 8 TB [WD Black SN850X](https://www.sandisk.com/products/ssd/internal-ssd/wd-black-sn850x-nvme-ssd) M.2 2280 NVMe SSD.
- 2.8K (2880x1920) display.
- MediaTek MT7925 (RZ717) Wi-Fi 7.
- 2nd Gen webcam.
- fingerprint reader.
- 2nd Gen input cover, US English.
- black bezel.
- 61 Wh battery.
- 60 W power adapter.
- [expansion cards](https://frame.work/marketplace/expansion-cards): four USB-C, one USB-A, one HDMI (3rd Gen), and two DisplayPort (2nd Gen). four fit at once.

i don't use the builtin display when at my desk. i usually have my two monitors connected.

### Peripherals

- dock: [CalDigit TS4](https://www.caldigit.com/thunderbolt-station-4/), Thunderbolt 4.
- Thunderbolt cables (old): [CalDigit Thunderbolt 3](https://www.caldigit.com/cables/), 2 m, active, TBT3-A20B-540, and a Belkin whose model i failed to note.
- laptop stand: [Vaydeer Aluminum Vertical Laptop Stand](https://www.vaydeer.com/products/vaydeer-double-vertical-laptop-stand), two slots, silver.
- main monitor: [Dell U2720Q](https://www.dell.com/support/product-details/en-us/product/dell-u2720q-monitor/overview), 27" 4K.
- second monitor: [Dell U2415](https://www.dell.com/support/product-details/en-us/product/dell-u2415/overview), 24" 1920x1200.
- monitor splitter: [Cable Matters Mini DisplayPort/DisplayPort MST hub](https://www.cablematters.com/pc-1195-153-mini-displayportdisplayport-splitter-2x-dp-1-hdmi.aspx), 2x DisplayPort and 1x HDMI. i frequently have to cycle a monitor to get it to detect.
- monitor arm: [Ergotron LX Desk Mount Monitor Arm, Tall Pole](https://www.ergotron.com/en-us/products/product-details/45-295#?color=white), white, 45-537-216. the pole is 35 mm, so LX Pro arms don't fit it.
- pen display: [Wacom Cintiq 16](https://101.wacom.com/UserHelp/en/TOC/DTK-1660.html) with an [ExpressKey Remote](https://estore.wacom.com/en-US/expresskey-remote-accessory-us-ack411050.html).
- keyboard: [Cherry Stream Keyboard TKL](https://www.cherry.de/en-us/product/stream-keyboard-tkl), wired, QWERTY, white-gray.
- mouse: [Logitech Lift Vertical Ergonomic Mouse](https://www.logitech.com/en-us/shop/p/lift-vertical-ergonomic-mouse), graphite, right-handed.
- game controller: [8BitDo SN30 Pro+](https://support.8bitdo.com/faq/sn30-pro-plus.html).
  - to connect, turn it on with power + A. 3 LEDs blink, then 1 stays on once it connects.
  - i had trouble getting fwupd to recognize my 8BitDo SF30 Pro controller and i'm unsure if changing the controller's boot mode (maybe L1 + R1 + Start) or using a custom fwupdmgr install fixed it. i used [macOS for the SN30 Pro+](https://support.8bitdo.com/firmware-updater.html) ([see issue](https://github.com/fwupd/fwupd/issues/1681)).
- webcam: [Logitech Brio 4K](https://www.logitech.com/en-us/business/shop/p/brio-4k-hdr-webcam). it frequently loses focus.
- phone charger: LX3 Wireless Charging Stand, Qi.
- backup drive: 8 TB [SanDisk Extreme Portable SSD](https://www.sandisk.com/products/ssd/external-ssd/portable-ssd-sandisk-extreme-usb-3-2).

### Desk

- [Bamboo, curved, UPLIFT standing desk with black v2-commercial C-frame 72" x 30"](https://www.upliftdesk.com/uplift-v2-standing-desk-v2-or-v2-commercial).
  - i'd get the flat edge next time and maybe a larger size.
- [8-outlet mountable surge protector](https://www.upliftdesk.com/8-outlet-mountable-surge-protector-uplift-desk).

i tried the [desk keyboard tray](https://www.upliftdesk.com/big-ultra-thin-keyboard-tray-system-uplift-desk) with the KBT009-BLK Quick-Adjust Mechanism and UPLIFT Track Spacer. i liked the extra dimension but ultimately it was too small and a little too bendy. i wish i hadn't got the curved desk, which makes the front incompatible with pretty much everything, including the keyboard tray.

## License (AGPLv3)

© Stephen Niedzielski.

### AGPL-3.0-only

This program is free software: you can redistribute it and/or modify it under
the terms of the GNU Affero General Public License, version 3 only, as published
by the Free Software Foundation.

This program is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
PARTICULAR PURPOSE. See the GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License along
with this program. If not, see <https://www.gnu.org/licenses/>.
