# AGENTS

- Use the Nix development environment for build, test, and lint commands.
- Prefer `nix develop -c <cmd>`.
- Do not run `dune` directly outside `nix develop`.
- Keep this file generic in the template. Add project-specific instructions only
  after the template has been copied into a real project.

## Quick Commands

- Test: `nix develop -c dune test`
- Build: `nix develop -c dune build`

## OCaml Conventions

- Every `.ml` file should have a corresponding `.mli`, except type-only files
  or intentionally tiny entrypoints.
- Qualify record construction: `{ Module.field = value }`.
- Prefer destructuring over projection: `let { Module.field; _ } = record`.
- When a function takes a record, destructure in the parameter:
  `fun { Module.field; _ } -> ...`.
- Prefer modules over loose top-level types and functions.
- In modules, use `t` as the primary type name.
- Keep associated functions in the same module as `type t`.
- Favor explicit module-qualified APIs at boundaries.
- Use s-expressions for expect tests where possible.
- Preserve existing comments unless they are obsolete; update them instead.
