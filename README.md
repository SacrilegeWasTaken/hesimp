## hesimp – Terminal Chess Engine in Haskell


`hesimp` is a compact chess engine written in Haskell with:

- **Full move legality** (including castling, en passant, promotion)
- **Check / checkmate / stalemate detection**
- **Per–player clocks** (wall–clock time)
- **Match score tracking**
- **Unicode chessboard rendering** with side–to–move perspective

It runs entirely in the terminal and is ideal as a playground for functional chess logic, or as a backend you can later expose via HTTP / WebSockets.

---

### Features

- **Complete move rules**
  - Pawns: single and double moves, captures, promotion, en passant
  - Knights, bishops, rooks, queens, kings with correct movement and blocking
  - Castling (both sides, with all required conditions)
- **Position evaluation helpers**
  - `isCheckmate` and `isStalemate`
  - Generation of all legal moves from a position
- **Game management**
  - `GameState` tracks:
    - Current turn
    - Board and attack information
    - Castling rights
    - En passant square
    - Check flags
    - White / Black score
- **User interface**
  - Interactive CLI game loop
  - Board automatically **flips to the side to move**
  - Unicode pieces:
    - White: `♙♘♗♖♕♔`
    - Black: `♟♞♝♜♛♚`
  - Coordinates shown along the edges
  - Per–player clocks in `MM:SS` format

---

### Quick start

#### Prerequisites

- GHC and `cabal-install` (or Nix if you prefer flakes)

#### Build and run

```bash
cabal build
cabal run hesimp
```

You will see a board like this (example):

```text
8 ♜ ♞ ♝ ♛ ♚ ♝ ♞ ♜
7 ♟ ♟ ♟ ♟ ♟ ♟ ♟ ♟
6 . . . . . . . .
5 . . . . . . . .
4 . . . . . . . .
3 . . . . . . . .
2 ♙ ♙ ♙ ♙ ♙ ♙ ♙ ♙
1 ♖ ♘ ♗ ♕ ♔ ♗ ♘ ♖
  a b c d e f g h

Turn: White
Score: White 0 - 0 Black
Time: White 00:00 | Black 00:00
White to move (e.g. e2e4, 'quit' to exit):
```

You type moves in coordinate notation:

- `e2e4`
- `g1f3`
- `e7e8` (promotion to queen is automatic)
- Castling is still given in long form, e.g. `e1g1`, `e1c1`, `e8g8`, `e8c8`.

Type `quit` to leave the game.

---

### Running tests

The project includes an Hspec test suite that checks:

- Fool's mate (checkmate in 2 moves)
- A standard stalemate pattern (KQ vs K)
- That the initial position is neither mate nor stalemate

Run:

```bash
cabal test
```

---

### Project structure

- **`app/Main.hs`**
  - CLI entry point
  - Game loop
  - Time tracking (per side, using `Data.Time.Clock`)
  - Human interaction (reading moves, error messages)

- **`app/Types/Game.hs`**
  - Core `GameState` definition
  - Move application:
    - `tryMove :: GameState -> Move -> Either MoveError GameState`
    - Handles:
      - Normal moves
      - Castling
      - En passant
      - Promotion
      - Updating checks, castling rights, en passant square, scores
  - Position evaluation:
    - `isCheckmate`
    - `isStalemate`
    - `isKingChecked`
    - `legalMoves`
  - Rendering:
    - `renderBoard :: Color -> Board -> String`
    - `renderGame  :: GameState -> String`

- **`app/Types/Board.hs`**
  - Internal board representation using `vector-sized`
  - `Board` and `Cell` types
  - Functions:
    - `createInitialBoard`
    - `getCell`
    - `calculateAttacks`
    - `getPieceAttackedCells`

- **`app/Types/Move.hs`**
  - `Pos` and `Move` types
  - Parsing:
    - `parsePosStr :: String -> Maybe Pos`
    - `parseMove   :: String -> Maybe Move`
  - Movement helpers:
    - `IntoMove` class
    - Straight / diagonal move wrappers
  - `MoveError` describing why a move is illegal

- **`app/Types/Piece.hs`**
  - `Color`, `PieceType`, and `Piece` definitions
  - `nextColor` helper

- **`app/Types/Utils.hs`**
  - Small helper typeclass `Downcast`

- **`test/Spec.hs`**
  - Hspec test suite exercising:
    - Checkmate detection
    - Stalemate detection
    - Basic move sequence helper (`playMoves`)

---

### How the engine thinks about legality

High–level pipeline for applying a move:

1. **Parse** user text (`parseMove`).
2. **Look up** the piece on the source square and check it belongs to the side to move.
3. **Dispatch by piece type**:
   - Pawns: direction, distance, captures, special cases.
   - Sliding pieces: direction match + path clearance.
   - Knights / king: pattern checks.
   - Special cases: castling, en passant.
4. **Apply move on a temporary board** (including promotions and special captures).
5. **Recompute attacks** via `calculateAttacks`.
6. **Reject the move** if the moving side's own king is in check afterwards.
7. **Update game state** (turn, castling rights, en passant, check flags, scores).

This separation makes it relatively easy to extend the engine (e.g. add repetition or 50–move rule detection) without changing the CLI.

---

### Extending the project

Some ideas you can build on top of the existing core:

- **Protocol adapters**
  - Wrap the logic into:
    - A JSON HTTP API (servant / wai)
    - A WebSocket server for online play
    - A UCI adapter for connecting to chess GUIs

- **Search / engine work**
  - Implement a simple minimax / alpha–beta search on top of `legalMoves`
  - Add an evaluation function (material, piece–square tables, king safety)

- **UX and tooling**
  - Add PGN export for played games
  - Add configurable starting time and increment (time controls)
  - Improve CLI with command history, undo, and move list display

The core rules and board representation are already in place; everything else can be layered on top.

---

### License

This project is licensed under the Apache 2.0 license, as specified in `LICENSE`.

