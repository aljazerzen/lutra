# `std` - Standard library

## Modules

- [`convert`](convert/index.md) - Type conversions
- [`ops`](ops/index.md) - Operators
- [`option`](option/index.md) - Nullable values
- [`array`](array/index.md) - Array functions
- [`math`](math/index.md) - Mathematical ops
- [`text`](text/index.md) - Text functions
- [`fs`](fs/index.md) - File system operations
- [`sql`](sql/index.md) - SQL interface
- [`date`](date/index.md)
- [`timestamp`](timestamp/index.md)
- [`time`](time/index.md) - Time-of-day helper functions.

## `anno` doc

```lutra
anno doc(const content: Text)
```

Annotates a definition with documentation.

## `anno` hidden

```lutra
anno hidden()
```

Annotates a definition to be hidden from documentation.

## `anno` metadata

```lutra
anno metadata(const name: Text)
```

Annotates a project with metadata.

## `anno` runner

```lutra
anno runner(const url: Text)
```

Annotates a project with default runner URL.

## `anno` rust_derive

```lutra
anno rust_derive(const macros: [Text])
```

Annotates a type with traits to `#[Derive]` when translating to Rust.

## `anno` inject_type

```lutra
anno inject_type()
```

Annotates an external function to receive its monomorphized function type,
injected into the runtime call so the native implementation can inspect
field names, enum variant labels, and optional-field presence.

## `anno` schema

```lutra
anno schema()
```

Annotates a module as the target of `lutra pull`.

Pulling the runner's interface replaces the contents of this module.

## `anno` external_root

```lutra
anno external_root()
```

Annotates a module as the root of external function ids.

External functions within this module are identified by their path
relative to this module, instead of their full path in the project.
When modules are nested, the nearest annotated ancestor applies.

## `type` Bool

```lutra
type Bool(Prim8)
```

A boolean value.

## `type` Int8

```lutra
type Int8(Prim8)
```

A signed 8-bit integer.

## `type` Int16

```lutra
type Int16(Prim16)
```

A signed 16-bit integer.

## `type` Int32

```lutra
type Int32(Prim32)
```

A signed 32-bit integer.

## `type` Int64

```lutra
type Int64(Prim64)
```

A signed 64-bit integer.

## `type` Uint8

```lutra
type Uint8(Prim8)
```

An unsigned 8-bit integer.

## `type` Uint16

```lutra
type Uint16(Prim16)
```

An unsigned 16-bit integer.

## `type` Uint32

```lutra
type Uint32(Prim32)
```

An unsigned 32-bit integer.

## `type` Uint64

```lutra
type Uint64(Prim64)
```

An unsigned 64-bit integer.

## `type` Float32

```lutra
type Float32(Prim32)
```

A 32-bit floating-point number.

## `type` Float64

```lutra
type Float64(Prim64)
```

A 64-bit floating-point number.

## `type` Text

```lutra
type Text([Prim8])
```

Unicode text of arbitrary length. Encoded as UTF-8.

## `type` Timestamp

```lutra
type Timestamp(microseconds: Int64)
```

An instant in time. Timestamp without a timezone.

Backed by a signed 64-bit integer, indicating microseconds since the Unix
epoch (1970-01-01T00:00:00.000 UTC), excluding leap seconds.

## `type` Date

```lutra
type Date(days_epoch: Int32)
```

Elapsed days since Unix Epoch (1970-01-01).

Backed by a signed 32-bit integer, representing number of days.

## `type` Duration

```lutra
type Duration(microseconds: Int64)
```

A duration of time, unrelated to calendar events. Can be negative.

Backed by a signed 64-bit integer, representing number of microseconds.

## `type` Time

```lutra
type Time(micros_midnight: Uint64)
```

Time of day, in the range [0, 24h).

Backed by an unsigned 64-bit integer, representing microseconds since midnight.

## `func` timezone_offset

```lutra
func timezone_offset(time_zone: Text, date: Date): Duration
```

Returns offset of a time zone from UTC on a given date.

## `type` Decimal

```lutra
type Decimal(Prim64)
```

Exact decimal value with a fixed `SCALE`, which is the number of digits past
the decimal point.
Currently, `SCALE` is 2. This will be configurable in the future.
Can hold values from `-10**(19-SCALE)` to `10**(19-SCALE)`.

