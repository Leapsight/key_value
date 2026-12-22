# key_value

An OTP library providing a Key-Value coding interface for Erlang maps and property lists, with support for nested paths.

## Build

```sh
rebar3 compile
```

## Test

```sh
rebar3 eunit
```

## Usage

Keys can be a single term or a nested path represented as a list of terms:

```erlang
%% Nested writes preserve the parent container type (map or proplist)
#{a => #{b => 1}} = key_value:put([a, b], 1, #{}),
[{a, [{b, 1}]}] = key_value:put([a, b], 1, []),

%% Existing intermediate containers keep their own type
#{a => [{x, 1}, {b, 1}]} = key_value:put([a, b], 1, #{a => [{x, 1}]}),
[{a, #{b => 1}}] = key_value:put([a, b], 1, [{a, #{}}]),

%% Reads
1 = key_value:get([a, b], #{a => #{b => 1}}),
default = key_value:get([a, missing], #{a => #{b => 1}}, default),

%% Removing a missing nested path leaves the structure unchanged
#{} = key_value:remove([a, b], #{}),
#{a => #{c => 2}} = key_value:remove([a, b], #{a => #{b => 1, c => 2}}),

%% Taking a value by nested path
{1, #{a => #{}}} = key_value:take([a, b], #{a => #{b => 1}}),
error = key_value:take([a, b], #{}).
```

`set/3` is an alias for `put/3`.

## Changelog

See [CHANGELOG.md](CHANGELOG.md).

## License

Apache License 2.0. See [LICENSE](LICENSE).
