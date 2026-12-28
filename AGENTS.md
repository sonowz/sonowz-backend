# AGENTS.md

## Project Overview

Haskell monorepo with 11 packages (1 shared library `sonowz-core`, 10 executables).
Uses **Stack** (LTS-24.11 / GHC 9.10.2), **Nix** for dev environment, **Polysemy** for effects,
**Relude** as custom prelude, **Servant** for HTTP APIs, **Opaleye** + PostgreSQL for database.

## Build Commands

```bash
# Build everything
# Note: NEVER clean build
stack build

# Build a single package
stack build sonowz-core
stack build sonowz-web

# Build and install all executables to ./bin/
stack install --local-bin-path=bin
```

## Linting and Formatting

There is no pre-commit hook. Both `hlint` and `ormolu` are available in the Nix dev shell (`nix develop`). Tell the user to add pre-commit for agent development.

## Testing

There are **no automated test suites** in this project. Do not add any. When it compiles and runs idle without crashing, it works. To run an executable:
```bash
# Run example
stack run sonowz-web -- --port 8080
```

## Package Structure

Each package follows this layout:
```
sonowz-<name>/
  package.yaml              # hpack config (generates .cabal)
  src/
    Main.hs                 # entry point (executables only)
    Sonowz/<Name>/
      Imports.hs            # package-specific prelude (re-exports Core)
      Env.hs                # runtime environment / config record
      App.hs                # application wiring / server setup
      <Domain>/
        Types.hs            # domain types
        Effect.hs           # Polysemy effect definition
        DB/
          Types.hs          # Opaleye table types (uses TemplateHaskell)
          Queries.hs        # database queries (uses Arrows)
      Web/
        <Feature>.hs        # Servant API handlers
```

Dependency graph: all packages depend on `sonowz-core`. Additionally:
`sonowz-web` -> `sonowz-auth`; `sonowz-news-combinator` and `sonowz-stock-noti` -> `sonowz-noti`.

## Code Style

### Language and Extensions

- **Language version:** `GHC2024` (all packages)
- **Default extensions** (in every `package.yaml`): `ApplicativeDo`, `DefaultSignatures`,
  `DeriveAnyClass`, `DerivingVia`, `DuplicateRecordFields`, `FunctionalDependencies`,
  `MonadComprehensions`, `NoFieldSelectors`, `NoImplicitPrelude`, `OverloadedLists`,
  `OverloadedRecordDot`, `OverloadedStrings`,
  `ParallelListComp`, `PartialTypeSignatures`, `StrictData`,
  `TypeFamilies`, `ViewPatterns`
- **Per-file pragmas** -- only add when needed beyond defaults:
  - `{-# LANGUAGE TemplateHaskell #-}` -- for `makeSem` (Polysemy) and `makeAdaptorAndInstance` (Opaleye)
  - `{-# LANGUAGE Arrows #-}` -- for Opaleye query arrow notation
  - `{-# LANGUAGE QuasiQuotes #-}` -- for URI literals

### GHC Options (all packages)

`-O2 -threaded -flate-specialise -fspecialise-aggressively -fplugin=Polysemy.Plugin -W -Wno-partial-type-signatures`

### Custom Prelude and Relude Conventions

`NoImplicitPrelude` is enabled globally. Every module must import its package prelude:
```haskell
import Sonowz.<Package>.Imports
```
This re-exports `Relude` (with mtl items hidden) + `Polysemy` core modules + `StdEff`.
Use `pass` instead of `pure ()` (Relude convention, enforced by HLint).

- **Unsafe module imports:** `Relude.Unsafe` must **NEVER** be imported unqualified. Always import `Relude.Unsafe qualified as Unsafe` so that unsafe functions are explicitly qualified (e.g., `Unsafe.head`, `Unsafe.fromJust`, `Unsafe.last`).
- **`Relude.Extra` usage:**
  - Prefer `Relude.Extra.Newtype (un)` for unwrapping single-field newtypes in function body. In function parameters, use pattern matching.
  - Use `Relude.Extra.Tuple` combinators (`fmapToFst`, `dup`, `toFst`, `toSnd`) for clean tuple transformation pipelines.

### Import Style

- **Post-qualified imports** (modern syntax):
  ```haskell
  import Data.Text qualified as Text
  import Control.Exception.Safe qualified as Exception
  import Relude.Unsafe qualified as Unsafe
  ```
- **Import ordering:** external libraries first, then `Sonowz.Core.*`, then package prelude, then local modules.
- **Open imports:** Only use unqualified open imports for:
  - Package preludes (`Sonowz.<pkg>.Imports`)
  - `.Types` modules (`<pkg>.**.Types`, where `<pkg>` is the current or direct parent package)
  - `OptEnvConf` and `Opaleye`
  - Modules re-exported by the current module

  Otherwise use explicit import lists or qualified imports.
  `ok: import Sonowz.Core.DB.Field (Uid)` | `no: import Sonowz.Core.DB.Field`

### CLI Arguments & Configuration (OptEnvConf)

- All executables standardise on `OptEnvConf` for command-line and environment variable parsing.
- Secrets **must** be supplied as environment variables (`env`) rather than CLI program positional arguments.
- CLI parsers use `p` prefix (`pEnv :: Parser Env`, `pConfig`, `pWarpPort`, `pPGSConnectInfo`).
- Set standard log level in `Main.hs` immediately after parsing configuration:
  ```haskell
  setStdLogActionLevel (if env.debug then Debug else Info)
  ```

### Naming Conventions

- **Full Words vs. Abbreviations:** Prefer full, descriptive names over arbitrary abbreviations for functions, types, and variables (e.g., `request` over `req`, `requestHeaders` over `hdr`). Abbreviations are reserved for standard domain acronyms (e.g., `SMA`, `KVS`, `DTO`), established patterns (`Env`, `env`, `App`), or short local helper parameters (e.g., `k`, `v`). Use single-quote suffix (`'`) for intermediate or transformed values (e.g., `titleSearchBody'`).
- **Modules:** `Sonowz.<PackageName>.<Domain>.<Subdomain>` hierarchy
- **Types:** `PascalCase`. Suffix with role when applicable: `*Dto`, `*WriteDto`, `*Table`, `*Config`, `*Env`
- **Functions:** `camelCase`
  - Logic & operations: `calc*` (computation), `parse*` (parsing), `fetch*` (network/external retrieval), `create*` (construction/generation)
  - Predicates: `is*` prefix for boolean checks (`isGoldenCross`, `isDeadCross`)
- **Effect interpreters:** `run<EffectName><Strategy>` (e.g., `runHTTPIO`, `runMQueueDBNoti`)
- **DB query functions:** descriptive verbs (`getKeyValue`, `insertNotification`, `selectOneNotification`)
- **Opaleye query helpers:** `q` prefix (`qSelectByUid`, `qInsertKeyValue`)
- **CLI parsers:** `p` prefix (`pConfig`, `pWarpPort`, `pPGSConnectInfo`)
- **Effect type aliases:** `*Effects` suffix (`DBEffects`, `HandlerEffects`, `WorkerEffects`)

### Type Annotations

- All exported/top-level functions must have type signatures.
- Partial type signatures (`_` wildcard) are acceptable for complex Polysemy effect rows:
  ```haskell
  stdEffToWebHandler :: Sem _ a -> Handler a
  ```
- `Members '[Effect1, Effect2] r =>` syntax for effect constraints.

### Deriving

Use explicit deriving strategies:
```haskell
newtype Uid = Uid Int
  deriving stock (Eq, Show, Read)
  deriving (Num, ToField, FromField, ToJSON, FromJSON) via Int

newtype DatabaseException = DatabaseException Text
  deriving stock (Show)
  deriving anyclass (Exception)
```
Standalone deriving for orphan-adjacent instances:
```haskell
deriving via Int instance DefaultFromField SqlInt4 Uid
```

### Effect System (Polysemy)

- Define effects as GADTs with `makeSem`:
  ```haskell
  data HTTP m a where
    FetchURL :: URI -> HTTP m Text
  makeSem ''HTTP
  ```
- Compose effect stacks with `&` (reverse application):
  ```haskell
  action & runHTTPIO & runReader config & embedToFinal & runFinal @IO
  ```
- Concatenate effect lists with the `<>` type operator:
  ```haskell
  type HandlerEffects = [Reader Env, HTTP, Error ServerError] <> DBEffects
  ```
- **Stateful effect interpreters:** Manage local state inside effect handlers by combining `reinterpret` with state effects (e.g., `evalState (mempty :: Map FilePath AudioTag) . reinterpret (\case ...)`).
- **Top-level application wiring:** Application entry points (`App.hs` / `runMainFn`) compose interpreters and handle unhandled domain errors via `runErrorAsLogging @SomeException`.

### Error Handling

- Model errors as Polysemy `Error` effects: `Error ServerError`, `Error HttpException`
- Exception types are newtypes deriving `Exception`:
  ```haskell
  newtype ParseException = ParseException Text
    deriving stock (Show) deriving anyclass (Exception)
  ```
- Use combinators from `Sonowz.Core.Error.Effect`: `runErrorAsLogging`, `mapErrorAs500`,
  `unsafeErrorToIO`, `catchAnyException`, `foreverCatch`
- Bridge IO exceptions via `fromExceptionSem` and `safe-exceptions`
- In web handlers, use `webLiftIO` to wrap IO, converting exceptions to `ServerError`

### Database Layer (Opaleye)

- Polymorphic record pattern for table types (each field is a type parameter):
  ```haskell
  data KVS c1 c2 c3 = KVS { uid :: c1, key :: c2, value :: c3 }
  ```
- Use `~` in DB `Types.hs` for lazy fields.
- Queries use arrow notation (`proc ... -> do ... returnA -< ...`).
- TH: `makeAdaptorAndInstance` for Opaleye/Profunctor instances.

## Haskell Conventions

1. **Applicative vs do**: Use `<$>`/`<*>` iff args are simple terms and fit 1 line; else `do`.
   `ok: f <$> a <*> b` | `no: (f <$> complexArg1) <*> complexArg2` (use `do`)
2. **Records**: Use `OverloadedRecordDot` (`r.field`, `(.field)`); not `NamedFieldPuns`, `RecordWildCards`, or `field r`. *(ext banned in HLint)*
   `ok: conf.width` | `no: let Conf {..} = conf in width` / `width conf`
3. **Qualified imports**: Use `ImportQualifiedPost` + full name alias; not pre-qualified or short aliases. *(post-qual in HLint)*
   `ok: import Data.Map.Strict qualified as Map` | `no: import qualified Data.Map.Strict as M`
4. **Point-free**: Use point-free iff 1 line; never use `curry`/`uncurry` for point-free style.
   `ok: f = g . h` | `no: f = curry (put . Pair)`
5. **Pure values**: Use `pure`; not `return`. For unit, use `pass`; not `pure ()`. *(HLint)*
   `ok: pure x` / `pass` | `no: return x` / `pure ()`
6. **LambdaCase**: Use `\case` whenever possible; not `\x -> case x of`. *(HLint)*
   `ok: \case Just x -> x; Nothing -> 0` | `no: \m -> case m of Just x -> x; Nothing -> 0`
7. **`&` operator**: Use `&` iff stacking effect handlers; not elsewhere.
   `ok: act & runReader e & runFinal @IO` | `no: x & f & g`
8. **Conditionals**: 2 branches -> `if-then-else`; >2 -> guards; never `if-then-else-if`. *(HLint)*
   `ok: f x | x>0 = 1 | x<0 = -1 | otherwise = 0` | `no: if x>0 then 1 else if x<0 then -1 else 0`
9. **Type disambiguation**: Use `TypeApplications` (`@T`) unless it requires introducing a type variable or typed hole; then inline sig.
   `ok: ask @ServantId` | `no: ask :: Sem _ ServantId`
10. **Deriving**: Always specify strategy (`via`/`stock`/`anyclass`); never bare `deriving` or `deriving newtype`.
    `ok: deriving stock (Eq, Show) / deriving (ToJSON) via Text` | `no: deriving (Eq, Show) / deriving newtype (ToJSON)`
11. **Read/Show**: Derive `Read`/`Show`; custom only if required or much clearer.
    `ok: deriving stock (Read, Show)` | `no: instance Show Foo where show (Foo x) = "Foo " <> show x`
12. **Exports**: Use `Type (..)` for types whose constructors are used elsewhere; don't implicitly export all functions; use explicit lists for libraries.
    `ok: module M (Env (..), run) where` | `no: module M where`
13. **Nested functor**: Use `<<$>>`; not `fmap . fmap` or `fmap (fmap f)`. *(HLint)*
    `ok: f <<$>> x` | `no: fmap (fmap f) x` / `(fmap . fmap) f x`
14. **Strictness**: Keep `StrictData`; mark lazy fields with `~`; never `NoStrictData`. *(HLint)*
    `ok: data T a = T { x :: ~a }` | `no: {-# LANGUAGE NoStrictData #-}`
15. **Type witnesses**: Use explicit `Proxy a`; never `AllowAmbiguousTypes`. *(HLint)*
    `ok: f :: Proxy a -> Int; f (Proxy @T)` | `no: {-# LANGUAGE AllowAmbiguousTypes #-}`
16. **Lifting IO**: Web handlers -> `webLiftIO`; other `Embed IO` -> `liftIO`; never `embed` for `IO` (`embed` = non-`IO` monad, `embedFinal` = `Final IO`).
    `ok: liftIO (readFile f)` / `webLiftIO (query db)` | `no: embed (readFile f)`
