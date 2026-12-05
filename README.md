# hive-chess

An IAddon that lets a language model talk about chess positions while a
specialized engine does the calculating. The model asks for analysis, legal
moves and variations through MCP tools, receives lines in Standard Algebraic
Notation with scores, writes annotations, and can put the annotated game in
front of a human in Nibbler.

The model never calculates. An engine (Lc0, Stockfish, any UCI engine)
calculates; the board core decides legality and notation; the model explains.

## Status

Started 2026-12-05. What exists:

- the domain contract, `modules/chess/proto/chess/v1/chess.proto`, and the
  DomainSpec generated from it (`clojure -M:domain gen`, `verify` passes);
- the ports, `src/hive_chess/ports.cljc`.

Everything else in the layout below is planned, not built.

## Method: proto first, correct by construction

The `.proto` is the source of truth. It declares the value types the tool
surface exchanges (Position, Line, Score, Wdl, Analysis, Annotation) and the
UCI engine session as a state machine with invariants:

| law | says |
|---|---|
| `:chess/searching-owes-bestmove`, `:chess/bestmove-owed-only-while-searching` | a search ends in exactly one `bestmove` |
| `:chess/search-needs-position` | `go` is never sent before a `position` |
| `:chess/no-position-before-ready` | nothing but the handshake is sent before `readyok` |

hive-domain compiles that into Malli schemas, test plans, a model for the
model checker and proof obligations. The engine adapter is written against
the machine, and its conformance to the machine is tested, so "sent `go`
while a search was running" is a refused transition instead of a bug to find.

```bash
clojure -M:domain gen      # regenerate the DomainSpec from the proto
clojure -M:domain verify   # rule on the emitted spec
clojure -M:domain check    # regenerate, then fail on git drift
```

`protoc` must be on the PATH for `gen`.

## Layout

| path | host | holds |
|---|---|---|
| `modules/chess/proto` | — | the contract |
| `modules/chess/src-generated` | all | the generated DomainSpec (data) |
| `src/hive_chess/ports.cljc` | all | `IEngine`, `IEngineCatalog`, `IBoardView` |
| `src/hive_chess/board.cljc`, `san.cljc`, `fen.cljc` | all | position, legal moves, notation |
| `src/hive_chess/uci.cljc` | all | UCI codec: render commands, parse `info` and `bestmove` |
| `src/hive_chess/pgn.cljc` | all | annotated game tree to and from PGN |
| `src/hive_chess/engine/process.clj` | JVM | a UCI subprocess behind `IEngine` |
| `src/hive_chess/view/nibbler.clj` | JVM | Nibbler behind `IBoardView` and `IEngineCatalog` |
| `src/hive_chess/addon.clj`, `tools.clj` | JVM | the IAddon and its MCP tool |

The portable core is plain Clojure with zero reader conditionals, so it runs
on the JVM, ClojureScript, clojurust and ClojureWasm. Everything
host-specific sits in a boundary namespace behind a port.

## Front ends

Nibbler is the first view. It has no remote-control interface, so the
integration has two parts: hive-chess reads the engine list Nibbler already
keeps (`~/.config/Nibbler/engines.json`: path, weights, backend), and it
shows a position by writing an annotated PGN and opening Nibbler on it.
The engine itself is driven directly over UCI.

Other front ends fit the same ports: the Lichess external-engine API
would put the same engine behind the Lichess analysis board, and a Stockfish
Wasm build would be a second `IEngine`
for the ClojureScript host.

## Status (2026-12-05)

Mounted as the `hive.chess` addon with one tool, `chess`:

| Command | Answer |
|---|---|
| `analyse` | engine lines (SAN, numbered text, eval from White's side, WDL) for `fen` + `moves`; `multipv`, `nodes`, `movetime_ms`, `depth` |
| `position` | FEN, diagram, side to move, legal moves in SAN, check and result |
| `line` | validates SAN or UCI moves; a refusal names the move, the ply and the legal moves |
| `annotate` | marks, comments and variations as PGN |
| `show` | writes the PGN and opens it in Nibbler |
| `engines` | the engines Nibbler knows (`~/.config/Nibbler/engines.json`) |

`hive-chess.pgn/parse` reads PGN back into the same tree `render` takes; a
property test checks that parse of render is the identity.

Test suite: 159 tests, 717 assertions (scripted UCI engine, one live Lc0
test, engine and view doubles). No engine is started at mount; the first
`analyse` starts one and `shutdown!` quits it.

Open: evidence bundle (`clojure -M:domain prove`), the portability run
under ClojureScript and cljw, a remote for this repository.
