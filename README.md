# my_config.el

Personal Emacs configuration, currently based on [Doom Emacs](https://github.com/doomemacs/doomemacs).

At the moment, this repository is intended to be used as Doom's private configuration directory (`$DOOMDIR`), not as a standalone Emacs package.

## What's included

- Doom module selection in `init.el`
- Personal configuration in `config.el`
- Extra package declarations in `packages.el`
- Emacs Custom settings in `custom.el`
- Project terminal regression test in `test/ide-test.el`

Notable packages/configured integrations include:

- `company` and `lsp-mode`
- `magit` and `diff-hl`
- `telega`
- `ement`
- `dirvish`
- `protobuf-mode`
- `capnp-mode`
- `eat`

## Dependencies

This section only lists direct system assets assumed by this config itself. Doom Emacs modules and third-party package/tool requirements are intentionally not duplicated here; refer to their own documentation.

On Arch Linux:

```sh
sudo pacman -S --needed \
  ttf-iosevka-nerd \
  ttf-nerd-fonts-symbols-mono \
  ttf-lxgw-wenkai-mono
fc-cache -fv
```

If you prefer installing the full Nerd Fonts collection:

```sh
sudo pacman -S --needed \
  nerd-fonts \
  ttf-lxgw-wenkai-mono
fc-cache -fv
```

Why these are listed here:

- `Iosevka Nerd Font Mono` is used as `doom-font` in `config.el`.
- `LXGW WenKai Mono` is used for CJK fontsets in `config.el`.
- `Symbols Nerd Font Mono` is used by Doom/`nerd-icons` UI icons.

## Installation

Install Doom Emacs first:

```sh
git clone --depth 1 https://github.com/doomemacs/doomemacs ~/.config/emacs
~/.config/emacs/bin/doom install
```

Then install this configuration as your Doom config directory:

```sh
git clone https://github.com/xz-dev/my_config.el ~/.config/doom
~/.config/emacs/bin/doom sync
```

Add Doom's binary directory to your shell `PATH` if desired:

```sh
export PATH="$HOME/.config/emacs/bin:$PATH"
```

After changing `init.el` or `packages.el`, run:

```sh
doom sync
```

## Project terminals

Use `SPC o t` for a shell, `SPC o p` for Pi, or `SPC o h` for Herdr. The latter two require `pi` or `herdr` on Emacs's `PATH`. Each command reuses its terminal for the current project. Press `C-x o` to switch back to the editor.

## Private local configuration

This configuration no longer loads gptel. `gptel-private.el.example` remains for reference. Git still ignores `gptel-private.el` to keep existing private endpoints and model names out of commits.

## License

MIT License. See [LICENSE](LICENSE).
