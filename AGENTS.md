# AGENTS.md

Haskell bot that plays Hanabi on hanab.live. One Cabal executable, `hanab-bot`.

Humans write conventions. Agents write structure: protocol, lobby, rules-level state, build, format, and the strategy typeclass. If a task needs a convention, stop and say a human must write it.

## Laws

- Do not implement conventions. Do not edit move choice, clue meaning, chop, finesse, or the bodies that fill `RefSieveCard`, `RefSievePlayer`, or `RefSieveGame`. Do not invent convention fields.
- The `Strategy` class is a lab. Only `RefSieve` may exist until the user asks for another strategy. Do not add a selector, a flag, or a comparison harness.
- When the user asks for a strategy, add `app/Strategy/<Name>.hs`, an instance of `Strategy`, and one wire-up. No plugin loader.
- 5-suit, no-variant only. Unknown variants must not be guessed. Do not remove the hardcoded suits unless the user asks.
- Do not redesign `Strategy`. Ask first. The class and the `Game`/`Player`/`Card` records are mutually recursive (the records' strategy fields use the class's associated types, and `decideMove` takes `Game s`), so they must stay co-located in `app/Strategy.hs`.
- Rules-level state updates live in `app/Strategy/Rules.hs`. Strategy interpret functions apply those rules, then update convention state. Move choice lives in the strategy module. Strategy code must not import the client stack; `app/Strategy/<Name>.hs` imports only `Game`, `Strategy`, and `Strategy.Rules`.
- `Move` and `Clue` are domain types in `app/Game.hs`. Their `ToJSON` instances are the only place move and clue wire format is rendered; strategies return `Move`, never wire `Value`.
- Chat command is `/join` only: a private `/join` from a user joins that user's pregame table. The bot leaves a table when it is the only player. Do not add commands.
- One process, one account: `--account N` reads `HANABI_USERNAME_N` and `HANABI_PASSWORD_N` from the environment. Do not add another credential path.
- Do not fill `prodConfig`'s host. Do not commit `.env`, passwords, or cookies. Do not log them.
- Logger name stays `hanab-bot`. Level comes from `LOG_LEVEL`. Do not add a second logging library.
- Cabal `build-depends` is the dependency list. Add a package only when the task needs it. `shell.nix` is a thin shell: GHC, `cabal-install`, `fourmolu`, `prek`.
- Format Haskell with stock fourmolu. No `fourmolu.yaml`. The pre-commit hook is `prek`. After a Haskell edit, `prek run fourmolu` on the touched files.
- Check with `cabal build`. If you did not run it, say so. Run `cabal test` when touching the test harness or pure logic under test. Do not grow the suite into a convention/backlog dump unless the user asks.
- No drive-by edits. Do not add a README, an event type, a dependency, or a refactor the task did not ask for.
- Known gaps below are not a backlog. Do not start them.
- If this file and the code disagree, stop and ask. Do not silently change either one.

## Map

- `exe/Main.hs` loads `.env`, picks localhost or prod from `USE_LOCALHOST`, logs in with a cookie, opens `/ws?client=bot`. Library modules live under `app/`; `cabal test` runs `test/`.
- `app/Game.hs` is the class-independent domain: `CardIdentity`, `Clue`, `Move`, `GameEvent` and its payload types, plus their wire `ToJSON`/`FromJSON`. It imports no local modules.
- `app/Strategy.hs` is `class Strategy`, `StrategyGame`, and the `Game`/`Player`/`Card` records with `initGame`, `initPlayer`, `initCard`, `ourPlayer`. It imports only `Game`.
- `app/Strategy/Rules.hs` is the shared rules-level apply for draw, clue, discard, play, misplay, and turn. It imports only `Game` and `Strategy`.
- `app/Client.hs` owns the connection, the receive loop, message dispatch, and reply routing.
- `app/Client/State.hs` is the `Client` record and the send plumbing.
- `app/Client/Records.hs` is the lobby/chat/game wire JSON. Flat records derive `FromJSON` via `genericFromJSON "<prefix>"` from `Game`; nested/variant shapes stay hand-written.
- `app/Client/Fold.hs` commits notes and dispatches each game event to strategy interpret. Unknown events leave the game unchanged and return a warning the client logs.
- `app/Client/Lobby.hs` handles table and game lifecycle; it sends `playerAction` with `toJSON (decideMove ...)` when it is our turn.
- `app/Client/Chat.hs` handles `/join`.
- `app/Strategy/RefSieve.hs` is the human strategy. Agents do not fill it in.
- `shell.nix` is the dev shell: GHC, `cabal-install`, `fourmolu`.

## Gaps

- `prodConfig` host is blank on purpose.
- Five suits and ranks are hardcoded.
- `RefSieve` does not implement a convention yet.
- Nothing selects among strategies, because there is only one.
- No pre-commit hook is set up yet (`prek` and its config are not installed).
- Test harness exists (`cabal test`); almost no behavioral coverage yet.
