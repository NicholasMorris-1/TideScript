# TideScript

TideScript is a DSL for peptide chemistry (SPLASH Onward! 2025 paper). `bin/main.ml` either interprets a `.tide` program and prints the resulting state, as it always has, or compiles it for a hardware backend. The current work (branch `opendrop-board`) models the **OpenDrop** digital-microfluidics board as **bigraphs / bigraphical reactive systems (BRS)**, so that experiments can be simulated and checked — and the BRS *is* the intermediate representation the compiler targets.

```
.tide ──parse──► expression ──Ir.of_expression──► Ir.program ──Json──► .json
                                                                         │
                                                              Ir.of_file │
                                                                         ▼
                                      BRS ◄──Experiment.compile── From_ir ─► Experiment.t
```

The JSON file is the seam: the front end emits one, a backend reads one, and neither depends on the other.

## The compiler (`bin/main.ml`)

```
tidescript program.tide                      interpret, print the state (no --target)
tidescript --target opendrop program.tide    compile, print the IR as JSON
tidescript --target opendrop -o out.json …   write it to a file instead of stdout
tidescript --target opendrop --emit brs …    build and run the BRS, report the run
tidescript --target opendrop --emit dot …    and write a diagram per state + transitions
tidescript --target opendrop --emit dot --svg -o dir …   render them with Graphviz
```

`--emit` is `ir` by default with a target and `state` without; `--list-targets` lists the backends (`opendrop` only, in `lib/target.ml`). Output goes to **stdout** unless `-o` is given (for `--emit dot`, `-o` is a *directory*, default `dot_output/<program>`), so compiling never writes to the tree by itself. `--cycles n` sets what a wait is modelled by.

`--emit brs|dot` reports reservoirs, frame count, `From_ir.timing`, state/transition counts, and how many states are finished/stuck/branching/wrong with the expected droplet positions — **branching or wrong states mean the program interferes with itself**, which is the main thing this pipeline is for. The state diagrams are named `<i>.dot` to match the URLs in the library's `transitions.dot`, so the rendered graph is clickable through to the boards. Note the IR is written to JSON and read back even here, so the CLI takes the same path a backend reading a file would.

## Build and run

- Use the nix shell: `nix-shell --run '...'` (first run unpacks nixpkgs 25.11; ignore the `-march=native` warnings). The opam switch `bigraph-tools` lacks `ocamlgraph`, so plain `dune` outside nix fails.
- **Build targets, not the whole project.** `dune build` with no target also builds `vendor/bigraph-tools`, whose `gbs` solver needs Boost and fails. Use:
  - `nix-shell --run 'dune build ./bin/main.exe ./bin/test_opendrop.exe ./bin/test_experiment.exe ./bin/test_ir_board.exe'`
  - `nix-shell --run 'dune exec ./bin/test_experiment.exe'` (≈20 s; prints a report, ends with `ok`, exit 1 on failure)
  - `nix-shell --run 'dune exec ./bin/test_opendrop.exe'` (ends with `all rules applied as expected`)
  - `nix-shell --run 'dune exec ./bin/test_ir_board.exe'` (≈30 s; ends with `ok`, exit 1 on failure)
- **Watch the disk.** Each nix-shell build adds to `/nix/store`; it filled a 76 GB disk twice during this work, and dune then dies with `write(): No space left on device`. `nix-collect-garbage` freed 18 GB.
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

## The IR (`lib/ir.ml`, `lib/json.ml`)

A flat, ordered list of **atomic steps over named samples**, with every protocol call inlined, every parameter substituted and every unit spelled out. It is backend-neutral: steps talk about samples, volumes and temperatures, never electrodes or fluxels. The lowering is **syntactic** — it does not evaluate the chemistry, so no masses or post-mix concentrations.

- Sections: `materials` (peptides/molecules/solvents as declared), `reagents` (declared solutions — what a backend must place before anything runs), `vessels` (resins and reaction vessels; OpenDrop ignores these), `steps`.
- Steps: `load`, `mix`, `combine`, `transfer`, `dispense`, `drain`, `set_temperature`, `agitate`, `hold`, `alias`, `output`. A step's subject is a sample unless marked `"<key>_kind": "vessel"`.
- `load` is **implicit**: inserted the first time a step mentions a declared reagent or material, so a backend need not work out what to put in a reservoir.
- `alias` exists because `alpha_convert` renames a protocol's own variables to `tmpN`; it ties the caller's name to the result.
- `agitate` **toggles** in TideScript (`agitate_toggle_rv_or_solution`), so the lowering tracks what is shaking and emits an explicit `on`/`off`.
- `Lower_error` for anything unresolved (a parameter that survived inlining, a sample used before it is declared); `Read_error` for bad JSON or a version mismatch on `tidescript_ir`.
- `json.ml` is a self-contained JSON value type, pretty printer (one line per step where it fits) and recursive-descent parser. Decoding JSON into an `Ir.program` lives in `ir.ml`, so a backend never touches JSON.

Beware: `substitute_var` in `functions.ml` had no cases for `add`, `drain`, `dispense`, `neat`, the resin/rv declarations or any `call` form but `Call_void`, so protocol parameters were silently left unsubstituted in exactly the operations an SPPS protocol is built from. Fixed, but **`Call_void` still evaluates a protocol body in an empty `init_env`** (`syntax.ml`), so *interpreting* a program that calls a void protocol touching a vessel raises `Not_found`. Compiling the same program works, since it does not go through that path.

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
- `from_ir.ml`: **the IR reader** — `Ir.program` → `Experiment.t` → BRS. Being written one piece at a time.
  - `reservoirs p` gives each declared reagent a dispensing unit, in declaration order; `board p` is the starting board. Four units means **at most four reagents** (a fifth is a `Read_error`), and a declared solution gets a reservoir even if the program never uses it.
  - `load` → `Experiment.dispense ~from`; `mix` → `move a site` then `mix a b ~into`, since `Experiment`'s mix draws *b* onto *a*'s cell; `set_temperature` → `heat zone t` **then** a move onto the zone (heater first, so the droplet never waits on a cold cell), reusing the zone the droplet is already on; `alias` renames a droplet; `output` is a no-op.
  - **Agitation is movement.** The OpenDrop has no agitator — neither `OpenDropV42.ino` nor OpenDropController has a mixing/shaking/shuttling routine (the firmware's only movement is the joystick calling `move_*`; its two magnets are for beads), so a droplet is shaken by switching its electrode and a neighbour's in turn. `agitate` only *marks* a droplet (no frames); `hold` emits `?cycles` out-and-back moves for everything currently shaking; `stop agitate` ends it. A droplet on a heat zone shuttles **within that zone** so it stays hot.
  - **Durations are not expanded.** `Dispense.java` spaces frames 500 ms apart (`delay(500 * i, …)`), so a cycle ≈ 1 s and `wait for 3 hours` would be ~10 000 cycles / ~21 600 states (the mix-heat-agitate example is already 71 states). A wait is `?cycles` cycles (default 2) and `From_ir.timing p` reports asked-vs-modelled time per wait; a wait with nothing shaking produces no frames. Real timing needs `Sbrs` rates.
  - `mix_sites layout` orders the open array cells from the board centre outwards, skipping wells, landing pads and heat zones; the first free one with a free neighbour (for the shuttle) wins — (3,7) on `Board.opendrop`.
  - Everything else (`combine`, `transfer`, `drain`, `dispense`, `changeTemp` on a vessel) raises `Read_error "... not implemented for OpenDrop yet"`.
  - **Merging consumes a droplet, not the stock.** A program may mix from `sol_x` twice; the IR loads a reagent once (a sample is a value there), so the reader dispenses another droplet from the reservoir when a mix needs one that is gone.
  - **Site selection avoids crossings, but does not plan paths.** `site_for` only accepts a cell both parents can reach without their column-then-row route running into another droplet. It picks better sites; it cannot route around anything.
  - **A mix ignores the equivalents and volume** the program asks for: one droplet merges with one droplet.
- `render.ml`: board-shaped Graphviz (neato, pinned positions from `(row,col)` params, regions behind fluxels, state and reagents shown inside fluxels, legend). `Render.write ?title file big`; `write_raw` gives the library's `Big.to_dot`.

## Tests and expected results

- `bin/test_opendrop.ml`: board structure/state diagrams, `move`, frame-by-frame top-left dispense (frames only fire in order), dispense from all four units.
- `bin/test_experiment.ml`: mix-heat-split experiment (39 frames, 65 states, finished, no branching, ab1 at (1,3), ab2 at (6,9)); interfering-droplets experiment (branch at `move d (2,3) -> (2,4)`, one finished state wrong). Renders the run to `dot_output/experiment/`.
- `bin/test_ir_board.ml`: the IR reader, **round-tripped through JSON on purpose** — each program is compiled to the IR, printed as JSON, parsed back from that text, and the board or BRS built from the result, so the reader is checked against real front-end output. `opendrop1.tide` → two full reservoirs; `opendrop_mix.tide` → 33 frames, 56 states, finished, `sol_z` at (3,7); `opendrop_heat.tide` → 37 frames, 63 states, zone (3,4) at `Heated(95.)` with `sol_z` on it. `opendrop_agitate.tide` → 71 states, shuttling within zone (3,4). Also checks that a fifth reagent is refused and that a wait with nothing shaking adds no frames.
- Examples: `opendrop1.tide` (8 steps, exercises protocols and `alias`), `opendrop_mix.tide` (mix only), `opendrop_heat.tide` (mix then heat). `test2.tide`/`test3.tide` are SPPS protocols that declare more reagents than the board has units.

## Open ends / ideas

- **Mix ratios and volumes.** The IR carries equivalents and a final volume; the OpenDrop reader ignores both. Honouring 1:3 means dispensing three droplets of one parent and merging them in turn.
- **Parking and interference.** `opendrop1.tide` compiles (73 frames, 136 states) but the BRS reports **3 branching states and 1 wrong**: `sol_z` is parked at (3,7), so energising (3,6) to move `new_solution` to the heater puts `sol_z` on an inactive fluxel linked to an active one and the physics `move` rule applies to it too. Needs a parking policy (keep products clear of cells that will later be energised, or deactivate behind a moving droplet). `--emit brs` is how you see this.
- **Routing.** `Experiment`'s `move` goes column-first then row and fails if another droplet is in the way; the reader chooses sites both parents can reach but does not plan paths.
- **No heater off.** The language has no way to switch a heater off (`Experiment.heat_off` is unreachable from `.tide`), so `changeTemp x to 21.0 C` leaves the heater on at room temperature, and `stop agitate` leaves the droplet parked on a live zone. Heat does not change droplet contents.
- **Timing is a stand-in.** A wait is a bounded number of shuttle cycles, not its real length (see `from_ir.ml`); `Sbrs` rates are the way to model duration properly.
- Wiring `From_ir` into the CLI (`--emit brs`), which currently refuses.
- Real heat-zone positions and reservoir geometry need confirming against the hardware.

## Conventions

- Work on feature branches; commit only when asked. Generated diagrams under `dot_output/experiment/` stay out of git.
