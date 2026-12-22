# Changelog

All notable changes to `key_value` are documented in this file.

## 1.2.1

### Fixed

- `get/2,3` no longer crashes with `case_clause` on proplists when `lists:keyfind/3` matches numerically equal keys of different types (e.g., `get(1, [{1.0, x}])` now returns `x`). Because `put/3`, `set/3` and `take/2` use `get/3` to traverse nested paths, they no longer crash on such paths either.
- `remove/2` no longer crashes with `case_clause` on nested proplist paths with numerically equal keys of different types (e.g., `remove([1, b], [{1.0, [{b, 1}]}])`).

## 1.2.0

### Changed

- **Breaking behavioral change**: `put/3` and `set/3` now preserve the parent's container type when creating missing intermediate levels for nested paths. Previously, missing intermediate levels inside a map defaulted to proplists (e.g., `put([a, b], 1, #{})` previously returned `#{a => [{b, 1}]}` and now returns `#{a => #{b => 1}}`). Existing intermediate containers keep their own type.
- Modernized internal map updates and lookups to use map syntax (`Map#{K => V}` and `#{K := V}` matching) instead of `maps:put/3` and `maps:find/2`.
- Updated EDoc comments for `put/3`, `remove/2`, and `take/2`, removing the inaccurate note claiming tuple keys were treated as lists.

### Fixed

- `remove/2` no longer creates empty intermediate keys when removing a non-existent nested path; it now returns `KV` unchanged (e.g., `remove([a, b], #{})` returns `#{}` instead of `#{a => []}`, and `remove([a, b], [])` returns `[]` instead of `[{a, []}]`).
- `take/2` no longer crashes with `case_clause` on proplists when `lists:keytake/3` matches numerically equal keys of different types (e.g., `take(1, [{1.0, x}])` now returns `{x, []}`).

### Added

- EUnit test coverage for nested `put/3`, `set/3`, `remove/2`, and `take/2` operations, mixed map/proplist containers, missing paths, error cases (`badkey`/`badarg`), and numeric key matching in `take/2`.
