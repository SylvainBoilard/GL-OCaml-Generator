# Working on XML registry patches

This directory contains the patches applied to `OpenGL-Registry/xml/gl.xml`
(submodule) before the bindings are generated. This file describes the
methodology to follow to create, modify, and reorganize them.

## How it works

- `dune` applies the patches with `(run git apply %{patches})` where
  `%{patches}` is `glob_files gl.xml.patches/*.patch`: **all** `*.patch` files
  are applied, in **byte-by-byte lexicographic order of their names**
  (equivalent to `LC_ALL=C sort`, not a locale-aware `sort`).
  Example: `30_get_texture_parameter` < `30_getmultisample_pname` <
  `30_getpname` (`_` = 0x5F < `p`).
- The target is a copy of the registry: the result is `_build/default/gl.xml`.
- A free-form preamble is allowed before the `--- a/gl.xml` line: some existing
  patches use it to explain their contents.
- Any other file in this directory (including this `AGENTS.md`) is ignored by
  the glob: only `*.patch` files are matched by the glob.

## Organization: one patch per group

The prefix notation uses x as a placeholder for a digit:

- `1x_*.patch`: adding or removing enum groups, **one group per patch**.
- `2x_*.patch`: length corrections (`len`).
- `3x_*.patch`: `value_type`/`value_group`/`value_length`/`value_for`
  attributes organized **by enum group** (e.g. `30_buffer_pname_arb.patch`,
  `31_texture_parameter_name.patch`).
- A new patch for a group without an existing patch uses the prefix for its
  category, replacing `x` with `0` (for example, `30_`) unless there is a
  conflict (see below).
- Do not create a patch that mixes several groups: incorporate the modifications
  into the patch for the relevant group.

## Attribute semantics

- On `<enum>`: `value_type="int|bool|float|int64"` (OCaml payload type),
  `value_group="Group"` (payload = enum from this group), `value_length="N"`
  (number of components; **default 1**, 0 = variable → runtime error).
- On `<param>`: `value_for="pname"` (this parameter's type/length depends on
  the runtime value of the selector parameter `pname`), `len="..."` (length;
  `COMPSIZE(pname)` with `value_for` triggers a lookup in the `value_length`
  table).
- Enums in a selector group without an explicit attribute have an `int` payload
  by default.
- Enums required only by extensions are out of scope.
- To determine an enum's attributes, consult the OpenGL documentation using the
  documentation tools available to you: GL 4 pages (up to 4.5) can be more
  complete than ES 3 pages; if the ES 3.2 documentation may be out of date,
  you can use the GL 4.5 pages as a reference for types.

## Method: rebuild patches by diff, not by hand

**Avoid editing a `.patch` file by hand** except for trivial cases: manual
edits can produce corrupted patches. Patches should generally be rebuilt by
`diff` between two successive states of the registry:

1. Start from `_build/default/gl.xml` (current state, patches already applied).
2. Copy it to `gl.xml.work` at the repository root (temporary file, to be
   deleted afterward) and make the desired XML modifications there.
3. Generate the patch:
   `diff -U3 --label a/gl.xml --label b/gl.xml _build/default/gl.xml gl.xml.work > gl.xml.patches/XX_nom.patch`
   then add the explanatory preamble (using `printf` + `cat`).
4. `rm gl.xml.work`, then validate your modifications by running
   `dune build @all` and `./diff-tool.sh`.

For a **reorganization** (merging/moving patches): rebuild each patch as a diff
between successive states starting from the base (`1x_`/`2x_` patches only),
replaying each patch's modifications in the new order. At the end, verify that
the resulting `gl.xml` is **identical** to the state before the reorganization
(diff against a reference copy): a reorganization must not change any attribute.

## Conflict resolution

If a conflict occurs while applying the patches:

1. figure out which patches are conflicting;
2. resolve conflicts in the patch with the **highest prefix**;
3. if the prefixes are equal, **increment the prefix of the shortest patch**
   (fewest lines) and resolve conflicts in that patch;
4. repeat this procedure as many times as necessary if a new conflict appears.

## Checks

- `dune build @all` passes, with no new warnings.
- `./diff-tool.sh -d` compares the generated `GL.ml`/`GL_stubs.c`/`gl.xml` files
  to `_refs/`; `./diff-tool.sh -P` promotes the generated files into `_refs/`
  after validation.
- OCaml type checks: write a test file and then compile it with
  `ocamlfind ocamlc -c -I _build/default/.GL.objs/byte -I _build/default test.ml`
  (dune's cmi files are named `gL.cmi`, with the first letter lowercase; do not
  add `-I +bigarray`, Bigarray is in the OCaml 5 stdlib).
- GCC on the stub:
  `gcc -O2 -c -Wall -Wextra -Wno-pointer-sign -I"$(ocamlc -where)" -o /dev/null _build/default/GL_stubs.c`.

## Known pitfalls

- `diff` returns **1** when it finds differences: keep that in mind when
  chaining this command with `&&` or `||`. Consider using `;` when in doubt.
- **Never delete files in `_build/` by hand**: the shared dune cache becomes
  inconsistent and subsequent builds are silently empty. If in doubt:
  `dune clean && dune build @all`.
- Compound commands (file modification followed by compilation, scripts in
  `/tmp`, worktree deletion outside the workspace) can be blocked by automatic
  approval: prefer simple calls.
