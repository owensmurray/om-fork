# changelog

## 0.8.0.0 - 2026-07-07

- Introduce `MonadRace` to decouple structured concurrency from
  `MonadUnliftIO`.
- `runRace` and `wait` now require `MonadRace` instead of
  `MonadUnliftIO`.
- `race` callbacks now run in a polymorphic `MonadIO` context rather
  than the caller's monad.

## 0.7.1.13 - 2026-03-01

- Supports GHC 9.14.
