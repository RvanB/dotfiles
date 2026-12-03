# Emacs-KP

Imported from [Kinneyzhang/emacs-kp](https://github.com/Kinneyzhang/emacs-kp/tree/c34bc211e68c8cad3feaa94a4adbd76bf3df7bf6), commit `c34bc211e68c8cad3feaa94a4adbd76bf3df7bf6`.

The import keeps the entry point (`ekp.el`), `lisp/`, the optional `native/` build source, and `COPYING`. Only the U.S. English hyphenation dictionary is bundled, with its original notice in `dictionaries/README_hyph_en_US.txt`. Its provenance and checksum are in the pinned [upstream dictionary manifest](https://github.com/Kinneyzhang/emacs-kp/blob/c34bc211e68c8cad3feaa94a4adbd76bf3df7bf6/dictionaries/MANIFEST.tsv).

Run `M-x rvb/justify-mode` in any buffer to enable justification. On first use the mode loads the local native module or offers to build it if `make` is available. The build uses the vendored source and requires an Emacs build with module support, a C compiler, and the Emacs module header. You can also rebuild with `M-x ekp-c-module-build` after enabling justification. The generated library and object files are ignored by Git.

Update by exporting the same paths from a chosen upstream commit and recording the new commit here. The imported files are unmodified.

Run `M-x rvb/hyphenate-mode` for greedy wrapping with the bundled U.S. English dictionary. Elfeed enables this mode by default in graphical article buffers.
