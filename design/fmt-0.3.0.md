# Canonical layout for syntax added after `0.2.9.3`

Status: **decisions recorded**, 2026-12-30; implementation pending.  The
canonical layout was accepted 2026-12-15 in `design/fmt-0.2.9.3.md` (commits
`72c1e5d`, `b4ae5d9`, `ccf92ff`; released in `0.2.9.3`).  `src/Format.hs` and
`test/FormatSpec.hs` were updated for later syntax, but most of those additions
had no recorded decision about line breaks, alignment, width or comment
barriers.  Settled decisions are in §2–§3; record-pattern layout in `match` is
deferred to `0.3.0.8` in §4.

## 1. Syntax added since the formatter

Excluding qualified export groups, which were discussed separately, thirteen
syntax forms or families were added after `0.2.9.3`:

| # | Syntax | Release | Status |
|---|---|---|---|
| 1 | `val rec` / `let rec` marker | `0.3.0` | Settled: inherits the ordinary binding rule. |
| 2 | Signed numeric literals (`-1`, `-3.5`, `-0x10`) | `0.3.0` | Atoms copied by span; covered by D2 and D19. |
| 3 | `foreign 'lib' effect Name ... end` and `'symbol' as name : type` operations | `0.3.0` | Settled: header and operation layout in §2.1. |
| 4 | `foreign 'lib' type Name close` | `0.3.0` | Settled: break before `type` when long (§2.1). |
| 5 | `opaque type Name [T] = representation` | `0.3.0` | Settled: formatted like an ordinary type alias with `opaque` prefix (§2.2). |
| 6 | `using name = acquire in body` | `0.3.0` | Settled: follows `let` and D30 (§2.3). |
| 7 | New import forms: package/native scopes, `as` aliases, `[_]`, selective names, directory groups | `0.3.0.2` | Settled in §3, including long-head and `[_]` breaks. |
| 8 | `module val name : T = expr` | `0.3.0.3` | Settled: ordinary `val` layout at top level (§2.4). |
| 9 | Omitted `val` field qualifier | `0.3.0.3` | Settled: inherits ordinary field/record rules; preservation of written/omitted form remains. |
| 10 | Record literal shorthand (`#{name}`, `#{val name}`) | `0.3.0.3` | Settled: inherits ordinary record rules; preservation of shorthand/expanded form remains. |
| 11 | Array comprehension `[ expr \| p in s [if g] \| ... ]` | `0.3.0.6` | Settled in §2.5. |
| 12 | Range literal `[start, step; bound]` | `0.3.0.6` | Settled in §2.6. |
| 13 | Array spread `...expr` | `0.3.0.6` | Settled in §2.7. |

Qualified export groups (`M [entries]`, `@P M [entries]`) were discussed with
`0.3.0.3` and are not part of this audit.

## 2. Settled decisions

### 2.1 FFI declarations

A `foreign effect` head stays one line when it fits; otherwise it breaks before
`effect`:

```marr
foreign 'sqlite_logical_name' effect Sqlite
  'sqlite3_open'  as open  : String -> Db;
  'sqlite3_close' as close : Db -> CInt32;
  'sqlite3_exec'  as exec  : (Db, String) -> CInt32
end
```

```marr
foreign 'sqlite_logical_name'
effect Sqlite
  'sqlite3_open'  as open  : String -> Db;
  'sqlite3_close' as close : Db -> CInt32;
  'sqlite3_exec'  as exec  : (Db, String) -> CInt32
end
```

The `effect … end` part is formatted exactly like an ordinary `effect`: every
operation is at `base+2`, `end` is at `base`, and the canonical final operation
has no required trailing `;`.  Operation types are formatted by the ordinary
type rules.

A `foreign 'lib' type Name close` declaration stays one line when it fits;
otherwise it breaks before `type`:

```marr
foreign 'libname'
type Name close
```

In each foreign operation, all `as` keywords align to one column derived from
the longest quoted C symbol in the block, and all `:` keywords align to one
column derived from the longest Mårran alias after `as`; at least one space
separates the columns:

```marr
'sqlite3_open'  as open  : String -> Db;
'sqlite3_close' as close : Db -> CInt32;
'sqlite3_exec'  as exec  : (Db, String) -> CInt32
```

When an operation does not fit, break in stages only as far as needed:

1. Break before `:`; the colon starts at `base+2` relative to the operation
   base, while the `as` alignment stays:
   ```marr
   'sqlite3_open'  as open
     : String -> Db;
   'sqlite3_close' as close
     : Db -> CInt32;
   'sqlite3_exec'  as exec
     : (Db, String) -> CInt32
   ```
2. If still too long, break before `as` at `base+2`; the symbol stays on its
   own line, the alias starts at `base+2`, and the colon keeps its alias-based
   column:
   ```marr
   'sqlite3_open'
     as open  : String -> Db;
   'sqlite3_close'
     as close : Db -> CInt32;
   'sqlite3_exec'
     as exec  : (Db, String) -> CInt32
   ```
3. If still too long, put `as alias` and `: type` on separate lines at
   `base+2`:
   ```marr
   'sqlite3_open'
     as open
     : String -> Db;
   'sqlite3_close'
     as close
     : Db -> CInt32;
   'sqlite3_exec'
     as exec
     : (Db, String) -> CInt32
   ```

### 2.2 `opaque type`

Format `opaque type Name [T] = representation` like an ordinary type alias with
the `opaque` prefix:

```marr
opaque type MyType = Type
```

The ordinary type-alias rules for type parameters, `=` and a long
representation apply.

### 2.3 `using`

`using name = acquire in body` follows the `let` binding shape D30: the body
follows `in` at the base of the `let`/`using`, including the expanded body
indentation and comment barriers.

### 2.4 `module val`

`module val name : T = expr` uses the ordinary `val` binding layout at top
level: one line when it fits; otherwise `=` ends the line and the initializer
starts at `base+2`.  The type annotation follows the ordinary type rules.

### 2.5 Array comprehensions

A comprehension that fits is one line.  Otherwise the element and its `|` stay
on the opening line, each generator starts a line at `base+2`, every non-last
item ends with ` |`, and `]` stands at `base` on its own line:

```marr
[y |
  x in [1, 2, 3] if x `<` 3 |
  y in [x, x `*` 10] if y `>` 1
]
```

A generator that does not fit breaks in stages, only as far as needed:

```marr
x in [1, 2, 3]
  if x `<` 3 |
y in [x, x `*` 10]
  if y `>` 1
```

```marr
x
  in [1, 2, 3]
  if x `<` 3 |
y
  in [x, x `*` 10]
  if y `>` 1
```

```marr
x
  in
    [1, 2, 3]
  if
    x `<` 3 |
y
  in
    [x, x `*` 10]
  if
    y `>` 1
```

The hierarchy is: whole generator one line; break before `if` at `+2`; break
after the pattern so `in` and `if` start at `+2`; then put `in`/`if` alone at
`+2` with the source/guard at `+4`.  Expressions inside a generator lay out by
their own rules.

### 2.6 Range literals

A range literal that fits is one line: `[start, step; bound]`.  Otherwise `[`
and `]` stand on their own lines at `base`, contents at `base+2`, with `;`
after `step`.  Prefer keeping `start, step;` together when it fits:

```marr
[
  start, step;
  bound
]
```

Otherwise put each operand on its own line:

```marr
[
  start,
  step;
  bound
]
```

The expressions may break further by their own rules.

### 2.7 Array spread

Write spread as `...expr` with no space between `...` and the operand.  The
`...` prefix and the start of its operand stay together on one line; the
operand itself may lay out its own internal breaks.  The array entry is
otherwise formatted by the ordinary array rule.

## 3. Imports: agreed baseline

1. If the whole import fits, keep it one line:
   `import @tui as T Widgets as W [draw]`.
2. If the selective list does not fit, keep the import head on the first line
   and use the D15 bracket rule: `[` ends the head line, entries one per line at
   `base+2`, `]` at `base`.  `[_]` is atomic and never splits inside the
   brackets.
3. A directory import uses the same rule; units are one per line at `base+2`,
   and a nested directory unit indents its own list two columns further;
   comments and blank lines remain barriers:
   ```marr
   import @tui 'widgets/buttons/' [
     Buttons [_]
     Util [draw]
   ]
   ```
4. If `import`, its scope and aliases, and the import unit do not fit on one
   line, break before the import unit; the unit starts at `base+2`, and its
   list follows the bracket rule from the unit's base:
   ```marr
   import @verylongpackage as T
     VeryLongModule as W [
       draw
       rectangle
     ]
   ```
5. `[_]` stays attached to its import unit.  If the header and the unit with
   `[_]` do not fit, break before the unit at `base+2`; the wildcard remains on
   the unit's line:
   ```marr
   import @native
     VeryLongNativeModuleName [_]
   ```

## 4. Backlog

- **Record-pattern layout in `match`.**  Settled and implemented in
  `0.3.0.8`: the pattern is `#{field; field = pattern; ...}` with no
  qualifiers or type annotations; fields use `;` and an optional trailing `;`,
  `...` is the last item when present, and the group collapses to one line
  when it fits, matching the record-literal layout.  Shape and corpus tests
  cover it in `FormatSpec`.

All other layout questions from this audit are settled and implemented.
