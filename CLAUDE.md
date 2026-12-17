# TideScript

TideScript is a DSL for peptide chemistry (SPLASH Onward! 2025 paper); `bin/main.ml` parses a `.tide` program from stdin and prints the resulting state. Backends for real hardware are in progress. The current work (branch `opendrop-board`) models the **OpenDrop** digital-microfluidics board as **bigraphs / bigraphical reactive systems (BRS)**, so that experiments can be simulated and checked.

## Build and run

- Use the nix shell: `nix-shell --run '...'` (first run unpacks nixpkgs 25.11; ignore the `-march=native` warnings). The opam switch `bigraph-tools` lacks `ocamlgraph`, so plain `dune` outside nix fails.
- **Build targets, not the whole project.** `dune build` with no target also builds `vendor/bigraph-tools`, whose `gbs` solver needs Boost and fails. Use:
  - `nix-shell --run 'dune build ./bin/test_opendrop.exe ./bin/test_experiment.exe'`
  - `nix-shell --run 'dune exec ./bin/test_experiment.exe'` (≈20 s; prints a report, ends with `ok`, exit 1 on failure)
  - `nix-shell --run 'dune exec ./bin/test_opendrop.exe'` (ends with `all rules applied as expected`)
- Render diagrams: `dot -Tsvg dot_output/<name>.dot -o dot_output/<name>.svg` (Graphviz is installed; the files set `layout=neato` themselves).
- `dot_output/*.dot|svg` for the board examples are committed; the per-state run diagrams in `dot_output/experiment/` (≈90 files, ~6 MB) are deliberately **not** committed.
- `lib/dune` uses `(include_subdirs qualified)`, so `lib/opendrop_bigraph/board.ml` is `Tidescript.Opendrop_bigraph.Board`. New test executables are registered in `bin/dune`.

## The bigraph library (vendor/bigraph-tools, Michele Sevegnani's OCaml `bigraph`)

API source of truth: `vendor/bigraph-tools/bigraph/src/*.mli` (online docs: https://www.dcs.gla.ac.uk/~michele/docs/bigraph/). Gotchas found the hard way:

- Modules are reached as `Bigraph__Big`, `Bigraph__Ctrl`, … The aliases live at the top of `lib/opendrop_bigraph/fluxel.ml`; other files `open Fluxel` to get them (incl. `Place`, `Link`, `Nodes`, `Ports`, `Expr`).
- **Call `R.select_path ()` once** when using `Solver.Make_SAT` (done in `fluxel.ml`). Without it the default GBS path compares control parameters exactly, so patterns like `Heated(any)` never match `Heated(95.)`.
- **Rule names must be globally unique.** `react.ml` caches each rule's flattened LHS by *name* (`flat_lhs_cache`); two different rules with one name silently share a pattern and stop matching. `Experiment.compile` prefixes names per compile (`exp<N>_step_<k>`).
- `effect` is a keyword in this OCaml version (5.3+); don't use it as an identifier.
- Faces are *sets* of names, so a node's ports are unordered: a rule can say "these two fluxels are linked" but not "the left neighbour". Direction comes from coordinates in control parameters.
- `Big.ion` does not check arity (`ion_chk` does). `Big.close` needs every name to be in the outer face.
- Control parameters: `Ctrl.Val (Expr.Int|Float|Str ...)` for values; on a rule LHS `Ctrl.Cons (None, Expr.Any)` matches anything, `Ctrl.Cons (Some "x", Expr.Any)` captures it as `x`, and the RHS uses `Ctrl.Expr (Expr.Var "x")`. A name captured twice must bind equal values (unification). `Float 65.` ≠ `Int 65`.
- `R.parse_react_unsafe ~name ~lhs ~rhs () eta`; `eta` maps RHS site j → LHS site i (`Fun.of_list [(j, i)]`, non-injective = copy contents). `R.bfs ~s0 ~priorities:[P_class hi; P_class lo] ~predicates:[] ~max f` raises `R.MAX` at the limit; lower classes fire only when no higher-class rule matches.
- Redex outer names may match closed links in the target (the board closes all its names).

## OpenDrop model (`lib/opendrop_bigraph/`)

Coordinates are **(row, col)**. The OpenDrop controller and `lib/backends/opendrop.ml` use **(x, y) = (col, row)**; `Board.xy x y` converts.

```
Board
├ HeatZone                 2x2 fluxels
├ Dispenser                ├ Reservoir(r,c)[Droplet[Reagent(s)] ×8]   └ Fluxel ×4
└ Fluxel(r,c)[ Active|Inactive  |  Heated(t)|Unheated  |  Droplet[Reagent ...]* ]
```
plus, in experiment states, a separate region holding `Step(k)` (program counter).

- `fluxel.ml`: controls (`fluxel_at r c` arity 4, `reservoir_at` arity 1, markers, `heated t`, `reagent s`, `step k`), `state`/`state_big`, generic marker-swap rules (`activate`, `heat_off`, …), `module R`.
- `board.ml`: layouts. `Board.opendrop` = 8×16 grid, heat zones at (3,4),(3,10) (**placeholder positions**), four dispensing units **inside the grid** at columns 0 and 15, rows 0–3 / 4–7, reservoirs drawn just outside (col −1 / 16). Neighbours are linked (link names `l_r1c2_r1c3`; edge ports get stub names). `build ?reagents layout` → (bigraph with a site per fluxel, site order); `fill` plugs states into sites.
  - Dispense sequences (`top_left` … `bottom_right`) are ported from **OpenDropController `src/main/java/com/Controller/Dispense.java`** (github.com/NicholasMorris-1/OpenDropController), including its frame-3 hand corrections. Each frame lists electrodes *toggled*, from all-off. Landing pads: (1,1), (6,1), (1,14), (6,14) in (r,c).
  - Known discrepancy: the GaudiLabs V4 firmware (`OpenDrop::dispense`) puts the reservoir at the middle of the edge (x=0, y=3) and draws liquid toward the corner; Dispense.java starts at the corner. We follow Dispense.java; only `toggles`/`reservoir` need changing if hardware disagrees.
- `rules.ml`: `piece`/`make_rule` (builds rules from labelled sites; labels pair LHS/RHS sites into `eta`), `fluxel_piece`, positioned `activate_at`/`deactivate_at`, physics `move` (droplet on an inactive fluxel → linked active fluxel, coords via captures) and `merge` (two droplets on one fluxel pool contents), `physics = [move; merge]`, and standalone per-unit dispense frame rules (`dispense`, `run_dispense`) used by `test_opendrop`.
- `experiment.ml`: composable experiments → one BRS.
  - Ops on named droplets: `dispense ~from name`, `move name (r,c)` (column first, then row, like backend `elec_route`), `mix ?shuttles a b ~into` (b onto a, merge, shuttle), `split ?axis name ~into:(n1,n2)` (contents copied to both halves), `heat zone t` / `heat_off zone`. Compose with `>>`, `seq`, `repeat`.
  - `compile ?layout ?reagents e`: a compiler tracks electrodes/heaters/droplet positions, emits **frames**; frame k becomes rule `Step(k) | changed cells before → Step(k+1) | after`. Only dispense-release and split frames touch droplets (and require them to be in place); otherwise droplets move only by physics, which is the higher priority class. Compile-time errors (`Compile_error`) for unknown droplets, routes through other droplets, occupied landing pads, etc.
  - `run b` → `finished` (all frames done *and* settled), `stuck`, `branching` (droplets interfere), `wrong` (finished but droplets not at `b.expected`), `trace`. Each frame is one transition; each physics move/merge is another transition with the same `Step`.
- `render.ml`: board-shaped Graphviz (neato, pinned positions from `(row,col)` params, regions behind fluxels, state and reagents shown inside fluxels, legend). `Render.write ?title file big`; `write_raw` gives the library's `Big.to_dot`.

## Tests and expected results

- `bin/test_opendrop.ml`: board structure/state diagrams, `move`, frame-by-frame top-left dispense (frames only fire in order), dispense from all four units.
- `bin/test_experiment.ml`: mix-heat-split experiment (39 frames, 65 states, finished, no branching, ab1 at (1,3), ab2 at (6,9)); interfering-droplets experiment (branch at `move d (2,3) -> (2,4)`, one finished state wrong). Renders the run to `dot_output/experiment/`.

## Open ends / ideas

- No timing: heat holds and durations could use `Sbrs`. Heat does not change droplet contents.
- Not yet wired to the TideScript language (`lib/syntax.ml`, `lib/backends/opendrop.ml`); the natural next step is compiling `.tide` OpenDrop programs to `Experiment.t`.
- Real heat-zone positions and reservoir geometry need confirming against the hardware.

## Conventions

- Work on feature branches; commit only when asked. Generated diagrams under `dot_output/experiment/` stay out of git.
