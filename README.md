# hive-chess

[![test](https://github.com/hive-agi/hive-chess/actions/workflows/test.yml/badge.svg)](https://github.com/hive-agi/hive-chess/actions/workflows/test.yml)
[![license: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

**A language model that talks about chess without making the chess up.**

Language models explain well and calculate badly. hive-chess splits the work:
a real engine (Lc0, Stockfish, any UCI engine) calculates, a rules core decides
what is legal and what is threatened, and the model explains. The result goes
on a real board, with comments, arrows and variations.

![A study of Morphy's Opera Game in Nibbler: threat arrows on the board, engine lines beside it, and a comment on the move below it](docs/nibbler-study.png)

*Morphy's Opera Game after 7. Qb3, as a study. The comment, the arrows and the
branch in the move list come from hive-chess: red for what White threatens,
green for what Black can play. The lines on the right are Lc0's.*

## What it does

- **Analyses** a position with your engine: lines in SAN, evaluation, win/draw/loss.
- **Explains every move**: what it did, what it threatens, what it left hanging.
- **Finds threats**: mates in one, winning captures, forks, pins, skewers.
- **Refuses illegal moves by name**, and answers the legal ones, so a model can correct itself.
- **Keeps studies**: a game you come back to, with branches, notes and arrows.
- **Searches your games**: import a PGN dump, then ask by player, opening, position or theme.
- **Answers questions typed on the board**, when the host has an agent to answer them.

It is an [`IAddon`](https://github.com/hive-agi/hive-addon) with one MCP tool,
`chess`. It runs no language model of its own.

## Quick start

You need Java 21, the [Clojure CLI](https://clojure.org/guides/install_clojure)
and, for analysis, a UCI engine.

```bash
git clone https://github.com/hive-agi/hive-chess
cd hive-chess
clojure -M:test:nrepl     # a REPL; or `clojure -M:test` to run the suite
```

```clojure
(require '[hive-addon.protocol :as addon]
         '[hive-chess.addon :as chess])

(def a (chess/addon-ctor {}))
(addon/initialize! a {})
(def call (:handler (first (addon/tools a))))

(call {"command" "explain" "moves" ["e4" "e5" "Bc4" "Nc6" "Qh5"]})
;; 3. Qh5  Queen to h5. Threatens mate: Qxf7#.
;;         Threatens Bxf7+ (wins the pawn on f7).

(call {"command" "line" "moves" ["e4" "e5" "Ke3"]})
;; chess/illegal-san, with the move, the ply, and:
;; legal: Nc3 Na3 Qe2 Qf3 Qg4 Qh5 Ke2 ...
```

(The answers are MCP results holding JSON; the comments above show the part
that matters.) Neither call needs an engine.

### Name an engine

Engines come from the list [Nibbler](https://github.com/rooklift/nibbler)
keeps in `~/.config/Nibbler/engines.json`. Without Nibbler, write it by hand:

```json
{"/usr/bin/stockfish": {"args": [], "options": {}}}
```

```clojure
(call {"command" "analyse" "nodes" 1000 "multipv" 2
       "fen" "4kb1r/p2n1ppp/4q3/4p1B1/4P3/1Q6/PPP2PPP/2KR4 w k - 1 16"})
;; best Qb8+   16. Qb8+ Nxb8 17. Rd8#   +M2
```

No engine starts when the addon mounts. The first `analyse` starts one and
`shutdown!` stops it.

### In hive-mcp

With [hive-mcp](https://github.com/hive-agi/hive-mcp) running, mount a checkout
through its `hot` tool:

```
hot inject path=/path/to/hive-chess resolve_deps=true
```

### The board

`show` opens any Nibbler on the annotated game. The live board of the
screenshot, which changes in place and has the comment and question boxes,
needs the [Nibbler fork](https://github.com/BuddhiLW/nibbler/tree/control-socket)
(branch `control-socket`). Point hive-chess at it in
`~/.config/hive-chess/config.edn`:

```clojure
{:command ["electron" "/path/to/nibbler/files/src"]}
```

## Commands

Name a position with `fen` and `moves` (SAN or UCI), or with the `game` id of
an imported game.

| Command | Answer |
|---|---|
| `analyse` | engine lines with SAN, evaluation and WDL; `multipv`, and one of `nodes`, `movetime_ms`, `depth` |
| `position` | FEN, diagram, side to move, legal moves, check and result |
| `line` | checks a line; a refusal names the move, the ply and the legal moves |
| `threats` | what each side threatens: mates, winning captures, forks, pins, skewers, promotions |
| `explain` | a comment for every move; with a search limit, engine evaluations and `?!` `?` `??` too |
| `annotate` | your marks, comments and variations as PGN |
| `show` | puts the game on the board, at ply `at` |
| `engines` | the engines it knows |
| `import`, `games`, `explore` | keep a PGN dump, find games in it, see what was played from a position |
| `themes`, `study`, `survey` | count themes, find positions that show one, compare a set of games with the rest |
| `session` | a study that lasts, below |

### Studies

`session do=open` starts a study of a game and answers its id. A study is a
file under `~/.local/share/hive-chess/studies`, so it outlives the process.

| `do` | does |
|---|---|
| `state` | the line, the position, the note, where the tree goes on |
| `goto`, `back`, `forward` | stand on another move |
| `play` | play `moves`; a new move opens a branch |
| `branch`, `prune` | add a line beside a move, or remove one |
| `note` | write on the move: `comment`, `mark`, `arrows` |
| `threats`, `explain` | with `draw`, also put the arrows on the board |
| `analyse`, `pgn`, `show` | search here, export, put on the board |
| `ask` | put `text` to the agent of the host |

### What a comment may say

A comment states facts read off the board, never a judgement:

```
6. Bc4      Develops the bishop to c4. Threatens mate: Qxf7#.
11... Nbd7  Develops the knight to d7. Threatens Nxe4 (wins the pawn on e4).
            Pin: the bishop on b5 pins the knight on d7 to the king on e8.
```

A capture wins material when the exchange on its square does: a static count,
with pinned pieces left out. Judgement comes from the engine, and only when you
give a search limit.

## How it is built

| Layer | Where | Runs on |
|---|---|---|
| rules, SAN, FEN, PGN, UCI codec | `board` `san` `fen` `pgn` `uci` | portable `.cljc` |
| threats, comments, themes, surveys | `tactics` `commentary` `themes` `survey` | portable `.cljc` |
| studies and the talk with an agent | `game` `study` `chat` | portable `.cljc` |
| ports: engine, catalog, board, stores | `ports` | portable `.cljc` |
| UCI process, files, Nibbler, addon | `engine/` `base/` `study/` `view/` `addon` `tools` | JVM |

All under `src/hive_chess`. The portable part has no host code, but the suite
runs it on the JVM only so far.

**The engine session is a checked state machine.** The protocol with the
engine is declared in [`chess.proto`](modules/chess/proto/chess/v1/chess.proto)
with its laws: a search ends in exactly one `bestmove`, `go` never comes before
a position, nothing but the handshake is sent before `readyok`. The adapter
asks the machine before every command, so sending `go` during a search is a
refused step and not a bug to find. The generated data, a TLA+ module and the
evidence bundle are in
[`modules/chess/src-generated`](modules/chess/src-generated).

**The agent is yours.** A study talks to any agent behind the ACP ports of
[propolis](https://github.com/hive-agi/propolis) (`:agent` in the config). On
hive-mcp that is a ling by default. Without one, `ask` answers
`chess/no-agent` and everything else works.

## Development

```bash
clojure -M:test          # the suite; public dependencies only
clojure -M:test:nrepl    # a REPL with the tests on the classpath
```

The aliases `:domain`, `:conformance` and `:evidence` regenerate the machine
from the proto and check the adapter against it. They need `hive-domain`, which
is not public, so they are for maintainers. Using or changing anything else
does not need them.

Not done yet: a Clojars release, and the portable core under ClojureScript.

## License

MIT, see [LICENSE](LICENSE). Nibbler is a separate GPL-3.0 program that
hive-chess starts and talks to over a socket; none of its code is included.
