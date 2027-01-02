# Seance plugins

Plugins for [Seance](https://github.com/linuxguydotdev/Seance), a terminal emulator you
extend in Common Lisp. Copy or link the ones you want into `~/.config/seance/plugins/`,
and load them by name in `init.lisp`.

| Plugin | Does |
|---|---|
| `which-key.lisp` | After the first key of a sequence such as Cmd-J, shows the keys that can follow |
| `modal.lisp` | Vim's modes: Escape, then vim's keys to move, select and yank, with Space as the leader key |
| `ghostty-themes/` | Builds a plugin with every theme Ghostty has, about 1,300, and updates it |

Both need a Seance that has `key-label`, from 30 December 2026 or later. `which-key.lisp` shows
the few words that were written for each key: the `:label` in a command's definition, the
`:description` that `define-keys` takes, or what `define-prefix` says about a group of keys, with
a `+` in front. If nobody wrote any, it's the command's name in a dimmer color.

## which-key

Keys run down each column, then across. The list fits the window and shows how many
bindings are hidden in the last slot when it runs out of space. Adjust the defaults
in `init.lisp` with

```lisp
(use-plugin :which-key)
(setf *which-key-max-height* 10      ; rows
      *which-key-column-width* 40)  ; characters, plus two spaces between columns
```

## modal

You type as always until you press Escape at the prompt. Then you're in normal mode: vim's keys
move over the screen and the scrollback, and Space is the leader key. `i` goes back to typing.
The bottom bar says which mode you're in, and each buffer has its own.

```lisp
(use-plugin :modal)
```

| Keys | Do |
|---|---|
| `h j k l`, `w b e ge`, `W B E gE`, `0 ^ $`, `{ }`, `%` | Move. A number before them repeats. |
| `gg G`, `H M L`, `Ctrl-D Ctrl-U Ctrl-F Ctrl-B`, `Ctrl-E Ctrl-Y`, `zt zz zb` | Go further, and scroll |
| `f F t T ; ,` | Find a character in the line |
| `/ ? n N * #` | Search, also in the scrollback |
| `v V`, `o` | Select characters or lines, go to the selection's other end |
| `y` and a motion, `yy`, `Y` | Yank |
| `iw aw iW aW ip`, `i` or `a` and a quote or bracket | What to yank or select |
| `p` | Paste into the shell, without running it. Return runs it. |
| `"a` to `"z`, `"A` to `"Z`, `"0`, `"+` | Name a register, add to it, the last yank, the clipboard |
| `i a I A` | Type again. In the line you're typing, the cursor goes where you were. |
| Space, `:`, `Ctrl-W`, `gt gT` | The leader key, a command by name, panes, tabs |
| `g?` | List all of these |

There's no deleting or changing, because what's on screen belongs to the program that wrote it.

Programs keep their own Escape. While vim or anything else runs in the shell, Escape goes to
it, and so does every other key. To move over the screen even then, press the leader key and
then Escape: Option-Space, Escape. When vim opens or closes, you're back to typing.

If your shell has vi keys (`bindkey -v`, `set -o vi`), the first Escape is the shell's, so you
edit the line as you're used to. A second one right after it goes to normal mode. The plugin
looks in the shell's configuration to see which keys it has. If it's wrong, say so:

```lisp
(setf *modal-shell-keys* :vi)           ; or :emacs
(setf *modal-escape* nil)               ; Escape is never ours, only Option-Space, Escape
(setf *modal-clipboard* nil)            ; y and p leave the clipboard alone, except with "+
(setf *modal-word-characters* "_-./~")  ; w takes in whole file names
```

The keys are in `*modal-normal-map*`, `*modal-visual-map*` and `*modal-operator-map*`, for
`define-key`. What you add to `*leader-map*` is after Space too. To check a change to the
plugin, run its tests with Seance's source:

```sh
sbcl --load path/to/Seance/load.lisp --load tests/modal.lisp
```

## ghostty-themes

The themes aren't in this repo. Build the plugin first, which takes a few seconds and
needs SBCL and an internet connection:

```sh
sbcl --script ghostty-themes/generate.lisp
```

That downloads the themes that Ghostty's newest code uses, and writes them to
`ghostty-themes/themes.lisp`. Then, in `init.lisp`:

```lisp
(use-plugin :ghostty-themes)
(use-theme :dracula)                    ; after the line above
```

To update the themes, run the same command again. It says which themes are new, changed
or gone, and Cmd-X `reload-plugin` loads them into a running Seance. A theme that's gone
stays there until you restart. If the download fails, you keep the themes you had.

A theme's name is Ghostty's in lowercase, with dashes and without accents: "Black Metal
(Bathory)" is `:black-metal-bathory`. To try one, press Cmd-E in Seance and type
`(use-theme :nord)`.

To build from theme files you have, such as an installed Ghostty's, name their folder:

```sh
sbcl --script ghostty-themes/generate.lisp /Applications/Ghostty.app/Contents/Resources/ghostty/themes
```

Ghostty gets its themes from
[iTerm2-Color-Schemes](https://github.com/mbadolato/iTerm2-Color-Schemes), which credits
the authors in its `CREDITS.md`. Each theme belongs to its author, and some don't allow
sharing copies, so check `licenses.yml` there before you publish a `themes.lisp`.
