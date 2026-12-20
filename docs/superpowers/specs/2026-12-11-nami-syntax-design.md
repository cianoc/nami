# Nami Syntax: Brackets, Lists and Vectors, and `!` Operators — Design

Status: approved by the user (2026-12-11). Size: a small change, built by the pattern session as its own short plan before or alongside P2.

## Intent

Writing patterns and synths should be as quick as Tidal's mini-notation and cl-collider's `[1 2 3]`, while staying ordinary Lisp. One syntax serves the whole library, so a bracket means the same thing in a synth and in a pattern.

## Decisions

### 1. Brackets (reader macros)

| Syntax | Reads as | Meaning |
|---|---|---|
| `[a b c]` | `(list a b c)` | at the same time: multichannel in a synth, a chord in a pattern |
| `{a b c}` | `(seq a b c)` | one after another; nesting subdivides |
| `#{a b c}` | `(cat a b c)` | one per cycle |
| `_` inside `{ }` or `#{ }` | `silence` | a rest |
| `#f(:freq 440 :amp 0.2)` | `(fields :freq 440 :amp 0.2)` | a fields map (amendment, 2026-12-13) |

- Elements are evaluated: `{x (fast 2 p) :c4}` reads as `(seq x (fast 2 p) :c4)`.
- `_` is special only inside `{ }` and `#{ }`.
- **Modifiers** (amendment, 2026-12-12; detailed 2026-12-19 for P2c in place of mini-notation strings). Inside `{ }` and `#{ }`, modifiers attach with **no whitespace** to atoms (keywords, symbols, numbers, `_`) and compound forms (`{...}`, `#{...}`, `[...]`, `(...)`, `#f(...)`):
  - `*r` → `(nami-patterns:fast r elem)` (`r` a positive rational);
  - `/r` → `(nami-patterns:slow r elem)` (`r` a positive rational; a rational literal such as `1/2` stays a rational, so `/` only modifies a non-integer LHS — write `{1}/2` to slow a bare integer);
  - `?` / `?p` → `(nami-patterns:degrade-by p elem)` (bare `?` defaults `p` to `1/2`; `p` a rational in `[0, 1]`);
  - `(k n)` / `(k n r)` → `(nami-patterns:combine (lambda (a b) (declare (ignore a)) b) (nami-patterns:euclid k n :rotate r) elem :structure :left)` (written without a comma so the `{ }` reader never fights the standard reader's comma rule; triggers only when `(` immediately follows with **no whitespace**; `r` defaults to `0`);
  - `!n` → repeats the element `n` times in the enclosing `{ }` or `#{ }` (`n` a positive integer);
  - `@w` → weight `w` (positive rational) in `(nami-patterns:timecat w1 e1 ...)` inside `{ }` (unweighted siblings default to `1`); `@w` inside `#{ }` signals a `reader-error`.
  - **Token safety:** Lisp tokens such as `*foo*` (earmuffs) and `set!` are unaffected because `*`, `/`, `@` require a positive rational immediately after and `!` requires a positive integer immediately after.
  - **Chaining:** Pattern-transforming modifiers (`*`, `/`, `?`, `(k n [r])`) wrap **left-to-right** (`:bd*2?` → `(degrade-by 1/2 (fast 2 :bd))`), then `!n` repeats the resulting element, and `@w` sets its weight in `{ }`. Under `*read-suppress*`, braces skip cleanly without looking up `nami-patterns` symbols or signalling errors.
- **Fields** (amendment, 2026-12-13). `#f( … )` reads as `(fields …)`, and the values are evaluated as usual: `#f(:freq (* 2 220))` is a `:freq` of 440. One exception: a symbol other than a keyword given as the value of `:instrument` is quoted, so `#f(:instrument tone)` reads as `(fields :instrument 'tone)`; an instrument is named, never held in a variable. An explicit quote, a keyword or a form after `:instrument` is left as written, and to take the instrument from a variable you call `fields`. Only `:instrument` in a key position counts. `#f` takes no numeric argument and must be followed directly by a proper list; anything else is a reader error. Under `*read-suppress*` (`#+(or) #f(…)`) it reads its list and signals nothing, as `{ }` does. `cat` stays `#{ }`.

### 2. Lists expand; vectors don't

- **A list always expands.** In a synth body, `(list …)` is multichannel (as today). In a pattern, a list in a value position (an event value or a field's value) is a chord: it expands into simultaneous notes, exactly as a tuple does, with SuperCollider's wrap rule. Tuples remain the internal form.
- **A list never reaches a synth parameter.** Because it always expands, there is no way to pass a list to a synth.
- **A vector is one array value and never expands**, in synths and patterns alike: `#(400 800 1200)`. This is how array parameters (plan 3b) receive data, e.g. `(fields :instrument 'bells :freqs #(400 800 1200))`.
- **Errors:** a vector sent to a non-array parameter, or a number sent to an array parameter, signals a clear error naming the parameter. The second suggests `#(…)`.

### 3. `!` operators

The `!` sits on the side whose structure (rhythm) is kept; on both sides, both. They replace `<>` and `p+`, `p-`, `p*`, `p/`.

| Operator | Tidal | Structure from | Values |
|---|---|---|---|
| `!>` | `\|>` (`#`) | left | fields merged, right wins (today's `<>`) |
| `!<` | `\|<` | left | fields merged, left wins |
| `>!` | `>\|` | right | right wins |
| `<!` | `<\|` | right | left wins |
| `!>!`, `!<!` | `\|>\|`, `\|<\|` | both | right wins / left wins |
| `!+` `+!` `!+!` | `\|+` `+\|` `\|+\|` | left / right / both | added |

The same three forms exist for `-`, `*`, `/` and `%` (mod).

- All take two or more arguments and fold left to right.
- Values combine as `value-op` does today (numbers, tuples, fields maps).
- `combine` and `merge-patterns` stay as the general functions underneath. `<>` and `p+`/`p-`/`p*`/`p/` are removed. `pmin`/`pmax` stay as functions with `:structure`.
- The operators are ordinary functions exported from `nami-patterns`; they don't need the readtable.

### 4. Where it lives

- A new system, `nami-syntax`, exporting a named readtable. Its only dependency is `named-readtables`. A file opts in with `(named-readtables:in-readtable nami-syntax:syntax)` (exact names: builder's choice).
- The standard readtable is never modified.
- The engine and pattern systems do not depend on `nami-syntax`.

### 5. Engine

Status: done in plan 3b, Task 5 (2026-12-14): see `docs/spec.md`, "Arrays" and "Array parameters".

No engine work now. When array inputs arrive in plan 3b, synth bodies follow the same rule: a vector is one array value and never expands; a list expands. `[ ]` in a synth body is just `(list …)`.

## Non-goals

- A SuperCollider-style front end (`pseq`, `pbind`): set aside; if ever wanted, it is syntactic sugar over generators.
- Tidal's mini-notation as strings (`steps` covers quick rhythms).

## Anti-goals

- One bracket meaning different things in synths and patterns.
- Any change to the standard readtable, or syntax that only works with it switched on (the operators and functions must work without it).

## Approaches considered

- **Brackets.** (A, chosen) `[ ]` means "at the same time" everywhere: list in synths, chord in patterns, matching cl-collider. (B) `[ ]` as `seq` in patterns and `list` in synths: each fits its own habit, but one bracket would mean "one after another" in one place and "all at once" in the other.
- **`cat` syntax.** `#<…>` looks most like Tidal, but Lisp reads `64>` as one symbol and editors can't pair `#<` with `>`. Rejected for `#{ }`.
- **Array values.** (Chosen) Vectors are arrays, lists always expand: explicit and visible in the pattern. (Rejected) Decide by the synth parameter's type: less typing, but the same pattern would mean different things depending on the synth that plays it. SuperCollider's double brackets (`[[…]]`) are the trap this avoids.

## Left to the builder

- Readtable and package names.
- How a list value becomes a tuple (at construction, at query, or in the renderer), provided behaviour matches tuples everywhere.
- Printing (e.g. tuples could print as `[60 64 67]`).
- Editor notes for `{ }` and `#{ }` in the guide.
