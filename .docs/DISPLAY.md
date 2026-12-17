# Display & Font Readability Configuration (Lenovo ThinkVision P40WD-40)

Verified system, X11, XFCE, Fontconfig, Kitty, and DDC/CI configuration for optimal font readability and color accuracy on this workstation.

> **Git tracking note:** Except for [`.config/kitty/local.conf`](../.config/kitty/local.conf) (tracked as a commented template with `--skip-worktree`), the XFCE, Fontconfig, X11, and `udev` files below are machine-local and intentionally ignored by [`.gitignore`](../.gitignore).

## Hardware & Link Summary

| Component | Verified Value |
|---|---|
| **Host / OS** | System76 Galago Pro (`galp5`), Ubuntu 26.04.1 LTS (Xubuntu / XFCE, X11), Linux `7.2.6-76070206-generic`, Intel Iris Xe (`0000:00:02.0`, `i915`) |
| **Monitor** | Lenovo ThinkVision `P40WD-40` (EDID Product `25780` / `0x64b4`, Serial `VKXM1966`, Mfg `2025 W1`, Firmware `2.0`, RealTek controller `0x09`) |
| **Panel Specs** | 39.7" IPS Black (`929 mm × 392 mm` active area), `5120×2160` native (~140 PPI), RGB vertical stripe (`0xb2 = 0x01`), 10-bit EDID (`8-bit+FRC` / `max bpc: 12`), 400 cd/m², 2000:1 typical contrast, Avg. ΔE < 2 |
| **Cable / Port** | **USB-C (laptop) → DisplayPort (`DP-1`)** (`subconnector: Native`, `link-status: Good`, `vrr_capable: 1`, `Broadcast RGB: Automatic`) |
| **Active Mode** | `5120x2160 @ 120.00 Hz` (`VIC 193`, primary); laptop panel `eDP-1` disabled |

### Why USB-C → DisplayPort Instead of HDMI

Over HDMI on this laptop, output was limited to `3840×2160 @ 60 Hz` (non-native aspect/blurry fractional scaling). Switching to **USB-C → DisplayPort (`DP-1`)** unlocked full native **`5120×2160 @ 120.00 Hz`** (`RGB 4:4:4`, VRR-capable), eliminating non-native horizontal stretching and doubling motion clarity when scrolling text.

*(Note: `/etc/X11/xorg.conf.d/99-monitor-modes.conf` contains a legacy `Monitor` section for `HDMI-1` at `1920x1080_120.00` and does not affect `DP-1`.)*

---

## 1. Monitor Hardware Controls (`ddcutil` & Physical OSD)

### DDC/CI Access Setup (`/dev/i2c-14`)

- Package installed: `ddcutil 2.2.5` (`/usr/bin/ddcutil`); `i2c_dev` is built into the kernel.
- Monitor bus: `/dev/i2c-14` (`AUX USBC1/DDI TC1/PHY TC1`, linked to `card1-DP-1`).
- Permissions: `/usr/lib/udev/rules.d/60-ddcutil-i2c.rules` (`SUBSYSTEM=="i2c-dev", KERNEL=="i2c-[0-9]*", ATTRS{class}=="0x03*", TAG+="uaccess"`) + `/usr/lib/udev/rules.d/73-seat-late.rules` grant `marcel` read/write ACL (`user:marcel:rw-`) on active `seat0` sessions.
- If `ddcutil` ever reports `EACCES` after package install or udev changes without rebooting:
  ```bash
  sudo udevadm control --reload-rules && sudo udevadm trigger --subsystem-match=i2c-dev
  # Optional fallback for SSH/non-seat sessions (requires re-login):
  sudo usermod -aG i2c marcel
  ```

### Applied VCP Settings (`Display 1`)

Verified via `ddcutil --display 1 getvcp 10 12 14 16 18 1A 60 86 87 ae b2 dc`:

| VCP Code | Feature | Setting | Notes |
|---|---|---|---|
| `0x10` | Brightness | `35` / `100` | Tuned down from `50` for indoor text comfort on the 400 cd/m² panel; unlocked in `sRGB` mode |
| `0x12` | Contrast | `75` / `100` | Factory default |
| `0x14` | Color Preset | `0x01` (`sRGB`) | Switched from `User 1 (0x0b)` to clamp wide gamut for accurate sRGB colors in X11 apps (`R/G/B = 100/100/100`) |
| `0x87` | Sharpness | `2` / `4` | Corresponds to OSD `50` (neutral midpoint; prevents text haloes; readable/writable even though omitted from `capabilities`) |
| `0x86` | Display Scaling | `0x02` | `Max image, no aspect ratio distortion` |
| `0xdc` | Display Mode | `0x00` | `Standard/Default mode` |
| `0xb2` | Sub-pixel Layout | `0x01` | `Red/Green/Blue vertical stripe` |

### Handy `ddcutil` Commands

```bash
# Read active settings
ddcutil --display 1 getvcp 10 12 14 87

# Adjust brightness (absolute or relative step)
ddcutil --display 1 setvcp 10 35
ddcutil --display 1 setvcp 10 + 5
ddcutil --display 1 setvcp 10 - 5

# Toggle Color Preset between sRGB (0x01) and User 1 (0x0b)
ddcutil --display 1 setvcp 14 0x01
ddcutil --display 1 setvcp 14 0x0b
```

### Physical OSD Checks (Not Self-Described via DDC/CI)

Vendor VCP codes `0xE0`–`0xFD` have no DDC/CI label metadata (`interpretation unavailable`), so confirm these directly in the monitor's physical OSD:

- **Advanced Settings → Over Drive:** **`Normal`** (not `Extreme`, which can cause inverse-ghosting fringes on scrolling monochrome text at 120 Hz)
- **HDR 10:** **`Off`** (X11/XFCE is SDR; enabling HDR locks OSD Brightness, Contrast, Color Mode, and Over Drive)

---

## 2. XFCE Display, DPI, GTK, Panel & Window Manager

All values below are live in XFCE (`xfconf`) and `~/.config/xfce4/xfconf/xfce-perchannel-xml/`:

### Display Profile (`displays` channel)

- **`ActiveProfile`:** `36ff19650e4d2641278640401abc419742d6c9ac` (`home_default_setup`)
- **`DP-1`:** `Active = true`, `Primary = true`, `Resolution = 5120x2160`, `RefreshRate = 120.000000`, `Scale = 1.000000`, `Position = (0, 0)`
- **`eDP-1`:** `Active = false`

### DPI, Xft & GTK Fonts (`xsettings` channel)

| Property | Value | Why |
|---|---|---|
| `/Xft/DPI` & `/Xfce/LastCustomDPI` | `144` | Aligns Xft scaling (`1.5 × 96`) cleanly with the monitor's ~140 PPI physical density and fixes prior DPI mismatch |
| `/Gdk/WindowScalingFactor` | `1` | Avoids integer `2×` over-scaling on top of `144 DPI` |
| `/Xft/Antialias` | `1` | Enable grayscale/subpixel antialiasing |
| `/Xft/Hinting` | `1` | Enable hinting |
| `/Xft/HintStyle` | `hintslight` | Switched from `hintfull` so modern fonts (`Inter`, `JetBrains Mono`) retain natural stem/curve shapes at 140 PPI |
| `/Xft/RGBA` | `rgb` | Matches physical `Red/Green/Blue vertical stripe` sub-pixels (`0xb2 = 0x01`) |
| `/Gtk/FontName` | `Inter 10` | Clean sans-serif UI font across GTK apps |
| `/Gtk/MonospaceFontName` | `JetBrains Mono 10` | Matches terminal/editor monospace family |
| `/Net/ThemeName` / `/Net/IconThemeName` | `Kanagawa-BL` / `elementary-xfce` | Preserved desktop themes |

### Panel & Window Manager (`xfce4-panel`, `xfwm4`)

- **`xfce4-panel` (`panel-1`):** `size = 32`, `icon-size = 20`, `autohide-behavior = 1`, `plugins/plugin-16/font = "Inter Display 12"` (AirGradient genmon)
- **`xfwm4`:** `/general/title_font = "Inter Bold 10"`, `/general/theme = "no-titlebar"`, `/general/use_compositing = false`

Reload commands after changing `xsettings` or panel properties:

```bash
xfce4-panel -r
xfdesktop --reload
```

---

## 3. Fontconfig (`~/.config/fontconfig/fonts.conf`)

Global defaults aligned with `Xft.*` so Qt, Electron/Chromium, Kitty, Emacs, and GTK agree:

```xml
  <match target="font">
    <edit name="antialias" mode="assign"><bool>true</bool></edit>
    <edit name="hinting" mode="assign"><bool>true</bool></edit>
    <edit name="hintstyle" mode="assign"><const>hintslight</const></edit>
    <edit name="autohint" mode="assign"><bool>false</bool></edit>
    <edit name="rgba" mode="assign"><const>rgb</const></edit>
    <edit name="lcdfilter" mode="assign"><const>lcddefault</const></edit>
  </match>
```

The pre-existing per-family rule forcing `Verdana` to `hintfull` is preserved below the global match.

---

## 4. Installed Fonts

- **`JetBrains Mono` (16 static TTFs in `~/.fonts/`):** `JetBrainsMono-{Thin,ExtraLight,Light,Regular,Medium,SemiBold,Bold,ExtraBold}{,Italic}.ttf`
- **`Inter` (system package in `/usr/share/fonts/opentype/inter/`):** resolves to `/usr/share/fonts/opentype/inter/Inter-Regular.otf`
- **`PowerlineSymbols`:** `/usr/share/fonts/opentype/PowerlineSymbols.otf`

---

## 5. Kitty Terminal ([`local.conf`](../.config/kitty/local.conf))

[`kitty.conf`](../.config/kitty/kitty.conf) loads `local.conf` last via `globinclude local.conf`. Local overrides stay out of git commits via `git -C ~ update-index --skip-worktree .config/kitty/local.conf`.

Active settings in `~/.config/kitty/local.conf`:

```ini
font_family      family='JetBrains Mono' style=Regular features='-calt -frac -ordn +zero -sinf'
bold_font        auto
italic_font      auto
bold_italic_font auto
symbol_map       U+E0A0-U+E0A3,U+E0B0-U+E0B3,U+E0C0-U+E0C7 PowerlineSymbols
font_size        11.0
modify_font      cell_height 110%
text_composition_strategy 1.0 15
text_fg_override_threshold 4.5 ratio
sync_to_monitor  yes
```

Notes on choices:
- **Static `style=Regular` (overriding `style=Light` variable font in `kitty.conf`):** cleaner stem weight and predictable `SemiBold` bold pairing from `~/.fonts/JetBrainsMono-*.ttf`.
- **`features='-calt -frac -ordn +zero -sinf'`:** keeps dotted/slashed zero (`+zero`) and disables ligatures (`-calt`) and unexpected fraction/ordinal/subscript substitutions.
- **`symbol_map ... PowerlineSymbols`:** supplies crisp Powerline glyphs for the custom [`tab_bar.py`](../.config/kitty/tab_bar.py) and tmux status bar without patching the font.
- **`font_size 11.0` at `144 DPI` (`modify_font cell_height 110%`):** `22 px` em-size (`11 × 144 / 72`) with breathing room between lines.
- **`text_composition_strategy 1.0 15` + `text_fg_override_threshold 4.5 ratio`:** subtle gamma/contrast boost for dark-background legibility while maintaining WCAG AA (`4.5:1`) contrast on dim palette colors.
- **`sync_to_monitor yes`:** synchronizes frame presentation with `120 Hz` on `DP-1`.

*(Note: Running GUI apps launched before DPI/font changes—such as Chrome—need a restart such as `chrome://restart` to pick up `Xft.dpi: 144`.)*

---

## 6. Verification Checklist

```bash
# 1. Link, resolution, and refresh rate
xrandr --query | grep -A2 -E "^(DP-1|eDP-1) "

# 2. Xft / DPI / hinting / subpixel order
xrdb -query | grep -E "Xft\."

# 3. Fontconfig resolution
fc-match -v "JetBrains Mono" | grep -E "family:|style:|file:|hintstyle:|rgba:|lcdfilter:"
fc-match -v "Inter"          | grep -E "family:|style:|file:|hintstyle:|rgba:|lcdfilter:"

# 4. Kitty font & symbol_map resolution
kitty --debug-font-fallback -e true

# 5. Monitor DDC/CI settings
ddcutil --display 1 getvcp 10 12 14 87
```
