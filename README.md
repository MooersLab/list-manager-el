![Version](https://img.shields.io/static/v1?label=list-manager&message=1.4.0&color=brightcolor)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![Emacs](https://img.shields.io/badge/Emacs-27.1+-purple.svg)](https://www.gnu.org/software/emacs/)

# List Manager

List Manager converts lists between the formats that org-mode and LaTeX
writers use every day. It turns dash lists, checklists, numbered lists,
TODO headlines, and LaTeX `\item` blocks into one another, extracts and
carries forward unchecked items, and repairs LaTeX list markup that
external tools such as 750words strip out. It is aimed at researchers and
writers who move the same content between org notes, slides, and
manuscripts.

## Features

- Convert dash, plus, asterisk, and numbered lists into LaTeX `\item`
  entries or complete `itemize` and `enumerate` environments.
- Convert freely among org dash lists, org checklists, org TODO
  headlines, and LaTeX items in every direction.
- Turn plain lines into `TODO` headlines at levels one through four, or
  into an org checklist with a `-`, `+`, or `*` marker.
- Extract, copy, or cut the unchecked items from a mixed checklist, in
  either org or LaTeX notation.
- Carry undone TODOs and unchecked boxes forward to a "Next Week"
  heading while preserving their categories.
- Restore backslashes and newlines that 750words removes from LaTeX
  keywords, and repair `\item` lists that were flattened into one line.
- Reflow prose to one sentence per line, add missing terminal periods to
  slide bullets, and remove blank lines from a region.
- Compare two lists, from two files or from two org headlines, and show
  the items unique to each.
- Sort an org checklist by priority codes such as `A1`, `A2`, and `B1`.
- Align the indentation of LaTeX `\item` lines in a region or in the
  enclosing environment.
- Mark the item on the current line as done by inserting `[\checked]`.
- Consolidate the lists from a week of dated LaTeX files into one list,
  in a buffer or in an org file.
- Move the current line, or the lines of the region, up or down to
  reorder the items of a list.
- Reach every command through the `C-c x` prefix keymap.

## Requirements

- GNU Emacs 27.1 or later.
- `org` and `cl-lib`, both of which ship with Emacs.
- For the Info manual: `makeinfo` from the Texinfo package.

## Installation

List Manager is not yet on MELPA. Install it manually for now.

### Manual installation

Clone the repository:

```bash
git clone https://github.com/MooersLab/list-manager-el.git
```

Then add the following to your init file:

```elisp
(add-to-list 'load-path "/path/to/list-manager")
(require 'list-manager)
```

### With use-package

```elisp
(use-package list-manager
  :load-path "/path/to/list-manager")
```

## Usage

Load the package, then select a region and call a command. Most commands
act on the active region.

```elisp
;; Load the package.
(require 'list-manager)
```

Select an org dash list and convert it to LaTeX items:

```
M-x list-manager-dash-list-to-latex-items
```

The same command is available from the prefix keymap as `C-c x d`.

### Example: dash list to LaTeX items

Before:

```
- First item
- Second item
- Third item
```

After `C-c x d`:

```latex
\item First item
\item Second item
\item Third item
```

### Example: extract unchecked items

Input:

```
- [ ] Buy groceries
- [X] Call doctor
- [ ] Write report
```

After `C-c x u`, a `*Unchecked Items*` buffer opens with:

```
- [ ] Buy groceries
- [ ] Write report
```

![Extracting the unchecked items of a checklist into their own buffer](images/extract-unchecked-items.gif)

### Example: lines to second-order TODO headlines

Before:

```
Draft the methods section
- Rerun the refinement
- [X] Upload the data to the PDB
```

After `C-c x T 2`:

```org
** TODO Draft the methods section
** TODO Rerun the refinement
** DONE Upload the data to the PDB
```

Existing bullets, numbers, checkboxes, and headline stars are removed
first. Checked boxes and `DONE` headlines become `DONE` headlines. Use
`C-c x T 1`, `T 3`, or `T 4` for the other levels. Blank lines are kept.

![Converting a mixed list to second-order TODO headlines](images/lines-to-todo-headlines.gif)

### Example: lines to a checklist with a chosen marker

After `C-c x M` and answering `+` at the prompt, the same lines become:

```org
+ [ ] Draft the methods section
+ [ ] Rerun the refinement
+ [X] Upload the data to the PDB
```

Org reads a line that starts with `* ` at column 0 as a headline. With
the `*` marker, unindented items therefore get one leading space.

![Converting lines to a checklist with the plus marker](images/lines-to-org-checklist.gif)

### Example: dash list to a complete itemize environment

Before:

```
- Apple
- Banana
- Cherry
```

After `C-c x i`:

```latex
\begin{itemize}
    \item Apple
    \item Banana
    \item Cherry
\end{itemize}
```

In the buffer, the command wraps the environment in `#+BEGIN_EXPORT latex`
and `#+END_EXPORT` lines so that org exports it unchanged.

### Example: restore LaTeX that 750words flattened

Before:

```
section{Data collection} begin{itemize} item Mount the crystal. item Collect 360 degrees of data. item Process the images. end{itemize}
```

After `C-c x R`:

```latex
\section{Data collection}
\begin{itemize}
\item Mount the crystal.
\item Collect 360 degrees of data.
\item Process the images.
\end{itemize}
```

![Restoring the backslashes and newlines that 750words removed](images/restore-latex-formatting.gif)

### Example: delete the redundant items of a list

Before:

```org
- Collect the diffraction data
- [X] Index the images
+ collect the diffraction data
1. Index the images
- Refine the structure
  * [ ] Refine the structure
- Deposit the coordinates
```

After `C-c x =`:

```org
- Collect the diffraction data
- [X] Index the images
+ collect the diffraction data
- Refine the structure
- Deposit the coordinates
```

The command compares the item text without the list markup and keeps the
first occurrence. With a prefix argument, `C-u C-c x =`, it ignores
letter case as well, so the third line is deleted too.

![Deleting the redundant items of a list written in several notations](images/delete-redundant-items.gif)

### Example: sort a checklist by priority code

Before:

```org
- [ ] B1* SSRL travel
- [X] C3 Order the cryoloops
- [ ] A2 GFA preparation
- [ ] A1 Taxes
```

After `C-c x S` with point on any item:

```org
- [X] C3 Order the cryoloops
- [ ] A1 Taxes
- [ ] A2 GFA preparation
- [ ] B1* SSRL travel
```

Completed items move to the top. Set
`list-manager-sort-checklist-done-first` to `nil` to sort them with the
open items.

### Example: consolidate a week of to-do lists

Each daily file of a writing log ends with a block of to-do items:

```latex
% TODO Items
\begin{itemize}[label=\unchecked]
\item Reply to my brother.
\item Rework the grant aims page.
\end{itemize}
```

Set the log root once:

```elisp
(setq list-manager-list-extract-root-directory "~/2026words/Content/")
```

Then `C-c x E d` gathers the lists of the last seven days into the
`*list-extract*` buffer, even when the week spans two monthly
subfolders. Repeated items are listed once. With a prefix argument, the
result goes to an org file.

## Commands and key bindings

Every command is bound under the `C-c x` prefix through the
`list-manager-map` keymap. The tables below group the commands by task.

### Unchecked item operations

| Key       | Command                                            |
|:----------|:---------------------------------------------------|
| `C-c x u` | `list-manager-extract-unchecked-items`             |
| `C-c x k` | `list-manager-extract-unchecked-items-to-kill-ring`|
| `C-c x c` | `list-manager-cut-unchecked-items`                 |
| `C-c x x` | `list-manager-cut-unchecked-items-to-kill-ring`    |

### Checklist conversions

| Key       | Command                                             |
|:----------|:----------------------------------------------------|
| `C-c x -` | `list-manager-convert-org-checklist-to-dash-list`   |
| `C-c x \` | `list-manager-convert-org-checklist-to-latex-items` |
| `C-c x [` | `list-manager-org-convert-list-in-region-to-checkboxes` |
| `C-c x ]` | `list-manager-org-convert-checkboxes-in-region-to-list` |

### Org-mode list operations

| Key       | Command                                            |
|:----------|:---------------------------------------------------|
| `C-c x m` | `list-manager-lines-in-region-to-org-list`         |
| `C-c x M` | `list-manager-lines-to-org-checklist`              |
| `C-c x o` | `list-manager-org-region-to-itemized-list`         |
| `C-c x #` | `list-manager-org-convert-unordered-to-ordered-list` |
| `C-c x p` | `list-manager-org-or-latex-add-periods-to-list`    |
| `C-c x f` | `list-manager-carry-forward-todos`                 |

### Lines and dash lists to LaTeX

| Key       | Command                                              |
|:----------|:-----------------------------------------------------|
| `C-c x l` | `list-manager-lines-to-latex-items`                  |
| `C-c x U` | `list-manager-lines-to-latex-items-unchecked`        |
| `C-c x N` | `list-manager-numbered-list-to-latex-items`          |
| `C-c x d` | `list-manager-dash-list-to-latex-items`              |
| `C-c x D` | `list-manager-org-dash-list-to-latex-items`          |
| `C-c x e` | `list-manager-org-dash-list-to-latex-items-enhanced` |
| `C-c x i` | `list-manager-org-dash-list-to-latex-itemize`        |
| `C-c x C` | `list-manager-org-dash-list-to-custom-latex`         |

### LaTeX to org conversions

| Key         | Command                                             |
|:------------|:----------------------------------------------------|
| `C-c x L -` | `list-manager-convert-latex-items-to-dash-list`     |
| `C-c x L [` | `list-manager-convert-latex-items-to-org-checklist` |
| `C-c x L t` | `list-manager-convert-latex-items-to-todo-headlines`|

### TODO headline conversions

| Key         | Command                                            |
|:------------|:---------------------------------------------------|
| `C-c x t -` | `list-manager-convert-todo-headlines-to-dash-list` |
| `C-c x t [` | `list-manager-convert-todo-headlines-to-checklist` |
| `C-c x t l` | `list-manager-convert-todo-headlines-to-latex-items` |
| `C-c x T -` | `list-manager-convert-dash-list-to-todo-headlines` |
| `C-c x T [` | `list-manager-convert-checklist-to-todo-headlines` |
| `C-c x T 1` | `list-manager-lines-to-first-order-todos`          |
| `C-c x T 2` | `list-manager-lines-to-second-order-todos`         |
| `C-c x T 3` | `list-manager-lines-to-third-order-todos`          |
| `C-c x T 4` | `list-manager-lines-to-fourth-order-todos`         |

### LaTeX environment operations

| Key       | Command                                          |
|:----------|:-------------------------------------------------|
| `C-c x I` | `list-manager-latex-region-to-itemized-list`     |
| `C-c x ,` | `list-manager-latex-convert-csv-to-itemized-list`|

### 750words recovery

| Key       | Command                                    |
|:----------|:-------------------------------------------|
| `C-c x B` | `list-manager-add-backslashes`             |
| `C-c x n` | `list-manager-restore-newlines`            |
| `C-c x R` | `list-manager-restore-latex-formatting`    |
| `C-c x r` | `list-manager-repair-stripped-item-list`   |

### Text manipulation

| Key       | Command                                          |
|:----------|:-------------------------------------------------|
| `C-c x s` | `list-manager-split-line-by-sentences`           |
| `C-c x b` | `list-manager-remove-blank-lines-in-region`      |
| `C-c x =` | `list-manager-delete-redundant-items-in-region`  |
| `C-c x w` | `list-manager-unwrap-to-one-sentence-per-line`   |
| `C-c x P` | `list-manager-org-list-package-functions`        |

### Comparing and sorting

| Key       | Command                         |
|:----------|:--------------------------------|
| `C-c x v` | `list-manager-compare-lists`    |
| `C-c x S` | `list-manager-sort-checklist`   |

### Aligning LaTeX items

| Key       | Command                                         |
|:----------|:------------------------------------------------|
| `C-c x a` | `list-manager-align-latex-items`                |
| `C-c x A` | `list-manager-align-latex-items-in-environment` |
|           | `list-manager-align-latex-items-with-indent`    |

### Marking items as checked

| Key       | Command                                              |
|:----------|:-----------------------------------------------------|
| `C-c x h` | `list-manager-insert-checked-after-item`             |
| `C-c x H` | `list-manager-insert-checked-after-item-and-advance` |

These two commands also keep the global keys of the former
`insert-checked` package, `C-s-d` and `C-s-S-d`.

### Consolidating lists across LaTeX files

| Key         | Command                               |
|:------------|:--------------------------------------|
| `C-c x E e` | `list-manager-list-extract`           |
| `C-c x E d` | `list-manager-list-extract-last-days` |
| `C-c x E r` | `list-manager-list-extract-range`     |
| `C-c x E o` | `list-manager-list-extract-to-org`    |

### Moving lines

| Key            | Command                                 |
|:---------------|:----------------------------------------|
| `C-c x <up>`   | `list-manager-move-line-or-region-up`   |
| `C-c x <down>` | `list-manager-move-line-or-region-down` |
|                | `list-manager-move-line-up`             |
|                | `list-manager-move-line-down`           |

The first two commands also keep the global keys of the former
`move-lines` package, `C-S-<up>` and `C-S-<down>`.

One command also carries a direct global binding: `C-c C-x n` for numbering
an unordered list.

Four former global bindings were removed because they collided with other
packages. Use the `C-c x` prefix for these commands.

| Removed key | Command                                           | Use instead |
| ----------- | ------------------------------------------------- | ----------- |
| `C-c p`     | `list-manager-org-or-latex-add-periods-to-list`   | `C-c x p`   |
| `C-c f`     | `list-manager-carry-forward-todos`                | `C-c x f`   |
| `C-c l`     | `list-manager-org-region-to-itemized-list`        | `C-c x o`   |
| `C-c C-l`   | `list-manager-delete-blank-lines-in-region`       | `C-c x b`   |

The last command was named `list-manager/delete-blank-lines-in-region`
before version 1.2.1. The old name still works but is obsolete.

## Merged packages

Version 1.3.0 merged five smaller packages into List Manager, and
version 1.4.0 merged a sixth, `move-lines`. Every
command and option now starts with `list-manager-`. The old names still
work as obsolete aliases.

| Former package       | Former command              | New command                              |
|:---------------------|:----------------------------|:-----------------------------------------|
| `org-lists-compare`  | `org-lists-compare`         | `list-manager-compare-lists`             |
| `org-sort-checklist` | `org-sort-checklist`        | `list-manager-sort-checklist`            |
| `align-latex-items`  | `align-latex-items`         | `list-manager-align-latex-items`         |
| `insert-checked`     | `insert-checked-after-item` | `list-manager-insert-checked-after-item` |
| `list-extract`       | `list-extract`              | `list-manager-list-extract`              |
| `move-lines` (1.4.0) | `move-line-or-region-up`    | `list-manager-move-line-or-region-up`    |

The other names follow the same pattern. For example,
`list-extract-last-days` is now `list-manager-list-extract-last-days`
and the option `align-latex-items-indent` is now
`list-manager-align-latex-items-indent`.

To migrate, replace lines such as `(require 'list-extract)` in your init
file with `(require 'list-manager)` and remove the old packages from
your load path.

## Configuration

No configuration is required. The package works out of the box.

The prefix keymap is bound to `C-c x`. To move it, rebind the keymap in
your init file after the package loads:

```elisp
(global-set-key (kbd "C-c y") list-manager-map)
```

## Info documentation

List Manager ships a Texinfo manual for the package and a second manual
for the test suite.

Build the Info files:

```bash
make info
```

Install them into your user Info directory, which needs no root access:

```bash
make install-info-user
```

Then add the directory to your init file:

```elisp
(add-to-list 'Info-directory-list "~/.local/share/info")
```

Read the manual inside Emacs:

```
C-h i m list-manager RET
```

## Running tests

List Manager includes an ERT suite of 381 tests that covers every public
command, several bidirectional round trips, edge cases, and two
performance checks.

Run the suite from the command line:

```bash
make test
```

Run it directly:

```bash
emacs --batch -Q -L . -l list-manager.el -l list-manager-test.el \
    -f ert-run-tests-batch-and-exit
```

Run the suite interactively inside Emacs:

```
M-x ert RET t RET
```

The expected result is:

```
Ran 381 tests, 381 results as expected, 0 unexpected
```

The test suite has its own Info manual, which `make info` also builds.
Read it with `C-h i m list-manager-test RET`.

## Project structure

```
list-manager/
├── list-manager.el          # Main package
├── list-manager-test.el     # ERT test suite
├── list-manager.texi        # Texinfo manual for the package
├── list-manager-test.texi   # Texinfo manual for the test suite
├── test/fixtures/           # Sample LaTeX files for the list-extract tests
├── Makefile                 # Build, test, and install automation
├── images/                  # Demo GIFs for this README
│   └── LICENSE              # CC BY 4.0 license for the images
├── scripts/
│   ├── demo.el              # Drives Emacs through the demos
│   └── make-gifs.sh         # Records the demo GIFs
├── README.md                # This file
├── LICENSE                  # GPL-3.0 license text for the code
├── CITATION.cff             # Citation metadata
├── CONTRIBUTING.md          # Contribution guidelines
└── CODE_OF_CONDUCT.md       # Contributor Covenant v2.1
```

## Contributing

Contributions are welcome! Please read [CONTRIBUTING.md](CONTRIBUTING.md)
for guidelines on how to submit issues, feature requests, and pull
requests.

## License

The code is licensed under the GNU General Public License, version 3 or
(at your option) any later version (SPDX: `GPL-3.0-or-later`). MELPA
requires a GPL-compatible license, and this one meets that requirement.
See the [LICENSE](LICENSE) file for details.

The section of `list-manager.el` that compares lists comes from
`org-lists-compare`, which was released under the MIT license. Its
copyright and permission notice is kept in that section, as the MIT
license requires. The MIT license is compatible with the GPL.

The images in the `images` folder are licensed under the Creative Commons
Attribution 4.0 International License (CC BY 4.0). See
[images/LICENSE](images/LICENSE) for details.

To record the GIFs again after a change, run `scripts/make-gifs.sh`. It
needs a graphical Emacs, `xvfb-run`, and ImageMagick. To record one GIF,
give its name, as in `scripts/make-gifs.sh delete-redundant-items`.

## Update history

| Version | Changes                                                                                                                                            | Date         |
|:--------|:---------------------------------------------------------------------------------------------------------------------------------------------------|:-------------|
| 1.4.0   | Merged the package `move-lines` into `list-manager.el`. Its four commands are now `list-manager-move-line-up`, `list-manager-move-line-down`, `list-manager-move-line-or-region-up`, and `list-manager-move-line-or-region-down`, and the old names remain as obsolete aliases. The global keys `C-S-<up>` and `C-S-<down>` are kept, and `C-c x <up>` and `C-c x <down>` were added. The package had no tests, so 13 tests were written, for 381 tests in total. | 2026 December 20 |
| 1.3.0   | Merged the packages `org-lists-compare`, `org-sort-checklist`, `align-latex-items`, `insert-checked`, and `list-extract` into `list-manager.el`, with their 162 tests, for 368 tests in total. Every command and option now starts with `list-manager-`, and the old names remain as obsolete aliases. Added keys for the new commands under `C-c x`. Fixed `list-manager-insert-checked-after-item` on dash items, which gave `-[\checked]  text` and now gives `- [\checked] text`. The package now requires Emacs 27.1. | 2026 December 20 |
| 1.2.1   | Refactored the code behind `list-manager-delete-redundant-items-in-region` into one helper per list notation and moved the key bindings into one table, with no change in behavior. Renamed `list-manager/delete-blank-lines-in-region` to `list-manager-delete-blank-lines-in-region` and kept the old name as an obsolete alias. Added 18 tests, for 201 tests in total, which cover the three commands that had no test, the new helpers, and the key table. Added a demo GIF for `C-c x =`, an SPDX license identifier (GPL-3.0-or-later), and the list of related packages. `scripts/make-gifs.sh` can now record a single GIF. | 2026 December 20 |
| 1.2.0   | Added `list-manager-delete-redundant-items-in-region`, bound to `C-c x =`, with 19 new tests, for 183 tests in total. The command deletes the repeated items in a list of plain lines, a dash list with the bullets `-`, `+`, or `*`, a numbered list, a checklist, or a list of TODO headlines. It also works on LaTeX `\item` lists from `itemize`, `enumerate`, and `description` environments and on LaTeX checklists, where an item runs up to the next `\item`, so wrapped items are handled as a whole. It compares the item text without the list markup, keeps the first occurrence, and ignores letter case with a prefix argument. | 2026 December 20 |
| 1.1.2   | Fixed ten bugs and added 15 regression tests, for 164 tests in total. `list-manager-carry-forward-todos` copies the unfinished lines unchanged and in order, so carried TODO lines stay headlines. It puts them on their own lines under existing Next Week headings, keeps the bullet when it checks a box, and leaves `SOMEDAY`, `CANCELLED`, and `CANCELED` headlines in place. The 750words recovery commands match keywords case-sensitively. The dash and numbered list conversions no longer add blank lines, change a percent sign, change letter case, or reach past the region. The two checkbox conversions keep the narrowing. Corrected the repository links. | 2026 December 20 |
| 1.1.1   | Refactored `list-manager.el` for readability with no change in behavior. Grouped the commands by task, extracted shared helpers, and removed dead comments. Added four demo GIFs and a CC BY 4.0 license for the images. This entry also records the removal of four clashing global key bindings on 2026 November 29. | 2026 December 20 |
| 1.1.0 | Added `list-manager-lines-to-first-order-todos` through `list-manager-lines-to-fourth-order-todos` and `list-manager-lines-to-org-checklist`, with 19 new tests.                    | 2026 November 8 |
| 1.0.0   | First public release. Fixed broken commands, unified the `list-manager-` prefix, expanded the suite to 130 tests, and added the GitHub scaffolding. | 2026 July 22 |


## Related packages

These Emacs Lisp packages from the MooersLab support the same writing
workflow in org-mode and LaTeX.

- [restore-latex-backslashes-el](https://github.com/MooersLab/restore-latex-backslashes-el)
  restores the backslashes of LaTeX in the current buffer or in a tex file
  on disk. It goes with the 750words recovery commands of List Manager.
- [text-replacements-el](https://github.com/MooersLab/text-replacements-el)
  applies text replacements while text is processed.
- [expand-contractions-el](https://github.com/MooersLab/expand-contractions-el)
  expands the English contractions in a buffer or in files on disk.
- [latex-speed-commands-el](https://github.com/MooersLab/latex-speed-commands-el)
  is an analog of the org-mode speed commands for LaTeX.
- [latex-fold-subsection-el](https://github.com/MooersLab/latex-fold-subsection-el)
  supports nested folding in LaTeX.
- [extract-index-el](https://github.com/MooersLab/extract-index-el)
  extracts the index keys from several LaTeX files.
- [extract-word-el](https://github.com/MooersLab/extract-word-el)
  extracts a search term and the text around it from a collection of
  LaTeX files.
- [org-weekly-schedule](https://github.com/MooersLab/org-weekly-schedule)
  generates a weekly schedule for writing activities from a day template.
- [mooerslab-functions-el](https://github.com/MooersLab/mooerslab-functions-el)
  holds the other home-made Emacs Lisp functions of the lab.

## Sources of funding

- NIH: R01 CA242845
- NIH: R01 AI088011
- NIH: P30 CA225520 (PI: R. Mannel)
- NIH: P20 GM103640 and P30 GM145423 (PI: A. West)

## Acknowledgments

- Portions of the original commands were drafted with the assistance of
  Claude.

