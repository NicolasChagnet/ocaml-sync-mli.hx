# ocaml-sync-mli

> [!INFO]
> This plugin was generated using an LLM.

A Helix Steel plugin that keeps an OCaml `.ml` in sync with its sibling `.mli`.

Run `:ocaml-sync-mli` from either file. The plugin parses both files with the
OCaml compiler libraries, finds declarations that exist in the `.mli` but not in
the `.ml`, and inserts them into the `.ml` buffer. The buffer is left modified,
so you can review the result, undo it, or save it to let `ocamlformat` clean up
the layout.

## Placement and order

A missing declaration is inserted at the closest position that preserves the
`.mli` order:

- after the furthest preceding `.mli` declaration that already exists in the
  `.ml`, or
- before the earliest following `.mli` declaration that already exists, or
- at the end of the file, or at the top of the module body when syncing inside
  a module, when neither exists.

The same rule applies inside matching modules, including functors and modules
with an explicit signature. A module that is entirely new gets a body generated
from its signature, so the generated stubs satisfy the signature where possible.

## What is inserted

| `.mli` declaration | Generated `.ml` |
| --- | --- |
| `val f : a -> b` | `let f = fun _ -> failwith "TODO: f"` |
| `val x : t` | `let x = failwith "TODO: x"` |
| `type t` | `type t = unit` |
| `type t = A \| B` | copied from the `.mli` |
| `exception E of t` | copied |
| `external f : ... = "..."` | copied |
| `module M : sig ... end` | the declaration plus an empty or generated `struct` |
| `module M : S` | the declaration plus stubs from `S` when `S` is defined in the same `.mli` |
| `module M = Other` | copied |
| `module type S = sig ... end` | copied |
| `open M` | copied |

Function stubs use the arrow labels from the `.mli`, so labeled and optional
arguments keep working. Other value stubs raise when the module is initialized.
Replace them before running the program.

## Install

Install the plugin with `forge`:

```sh
forge pkg install --git https://github.com/NicolasChagnet/ocaml-sync-mli.hx.git
```

Add the plugin to `init.scm`:

```scheme
(require "ocaml-sync-mli/main.scm")
```

For a manual install, clone the repository to
`~/.config/helix/plugins/ocaml-sync-mli` and use
`(require "plugins/ocaml-sync-mli/main.scm")` instead.

Restart Helix after changing `init.scm`. A keybinding is optional; add it to an
existing keymap table:

```toml
# inside your existing [keys.normal.space] table
"s" = ":ocaml-sync-mli"
```

The sibling `.ml` must exist or already be open in a buffer. Running the command
from the `.mli` opens the `.ml` and applies the changes there.

## Requirements

- Helix with the Steel plugin engine.
- `ocaml` on `PATH` with `compiler-libs`, which is part of a normal compiler
  install. The plugin runs the helper as:

  ```
  ocaml -I +compiler-libs ocamlcommon.cma sync_mli.ml <file.mli> <file.ml>
  ```

- The helper is written against the OCaml 5.5 parse tree, where several AST field
  names changed. It uses the `ocaml` on `PATH`, not the project's opam switch.

## Limitations

The plugin leaves declarations alone when it cannot translate them safely:

- `include` declarations, because module and module type names are in different
  namespaces.
- class and class type declarations.
- recursive modules, module substitutions, and type substitutions (`:=`).
- partially present groups, such as a type group with only one member present,
  or an extension constructor group with only some constructors.
- module types imported from another module. These are not expanded, so the
  generated module body is empty and the compiler reports what is missing.

Skipped declarations appear as a count in the status line. When the helper is run
manually, the warnings go to stderr.

## Debugging

Run the helper by hand to see its `OK` or `ERR` output:

```sh
ocaml -I +compiler-libs ocamlcommon.cma \
  ~/.local/share/steel/cogs/ocaml-sync-mli/sync_mli.ml \
  path/to/file.mli path/to/file.ml
```

The plugin looks for the helper in the forge cogs directory first, then in a
local plugin directory next to `init.scm`. If you move the plugin, adjust
`helper-path` in `main.scm`.
