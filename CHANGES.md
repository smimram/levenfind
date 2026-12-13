0.3.0 (unreleased)
=====

- Much more memory efficient implementation.
- Add `--distance` option to choose between Levenshtein (default) and OSA (stdlib's implementation, which takes transpositions into account).
- Add `--summary` option.
- Add `--same-name` option.
- Report elapsed (wall-clock) time instead of CPU time.

0.2.1 (2025-10-10)
=====

- Add `--parallelism` option.
- Add `--exclude` option.
- Add `--log` option.
- Add `--filename` option.

0.2.0 (2022-12-22)
=====

- Exploit multiple cores (we now need OCaml 5).
- Add `--quiet` option.

0.1.0 (2021-01-03)
=====

- Initial release.
