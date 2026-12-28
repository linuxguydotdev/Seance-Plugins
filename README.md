# Seance plugins

Plugins for [Seance](https://github.com/linuxguydotdev/Seance), a terminal emulator you
extend in Common Lisp. Copy or link the ones you want into `~/.config/seance/plugins/`,
and load them by name in `init.lisp`.

| Plugin | Does |
|---|---|
| `which-key.lisp` | After the first key of a sequence such as Cmd-J, shows the keys that can follow |
| `ghostty-themes/` | Builds a plugin with every theme Ghostty has, about 1,300, and updates it |

`which-key.lisp` needs a Seance that has `define-prefix`, from 28 December 2026 or later. That's
also how you say what a group of keys is for, which it shows next to the key.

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
