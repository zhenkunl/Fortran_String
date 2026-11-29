# Fortran_String

A modern, self-contained Fortran 2008 dynamic variable-length string library (`string_t`).

## Highlights

- **Memory-safe by default**: Uninitialized `string_t` variables are transparently treated as the empty string `""` across all operators, methods, and I/O routines.
- **Strict length-sensitive comparisons**: `==`, `/=`, `<`, `<=`, `>`, `>=` preserve trailing whitespace (`'123' /= '123 '` and `'123' < '123 '`).
- **Safe 1-based & negative indexing**: `at(idx)`, `slice(start, end, step)`, `starts_with`, and `ends_with` support Python-style negative indices (`-1` = last character) and safe bounds clamping without out-of-bounds crashes.
- **Vectorized (`elemental`)**: Constructors, operators, predicates, numeric parsers, and scalar methods work seamlessly on `string_t` arrays.
- **Rich text & numeric API**: `strip`/`lstrip`/`rstrip`, `replace`, `split`/`join`, `ljust`/`rjust`/`center`, `append`/`insert`/`erase`, character predicates (`is_digit`, `is_alpha`, ...), `int8..64`/`real32..128`/`complex32..128`/`logical` formatting and strict parsing (`to_int*`, `to_real*`, `to_logical`, `to_number`).
- **Complete DTIO**: Formatted (`DT`, `DT(w)`, `LISTDIRECTED`, `NAMELIST`) and length-prefixed unformatted round-trip I/O.
- **ANSI terminal styling**: `colorize(fg, bg, style)` with 16 foreground/background colors and composable styles (`bold`, `underline`, `italic`, etc.).
- **Modular Fortran 2008 architecture**: Clean submodule layout (`src/submodules/`) with zero external dependencies and built-in CTest suite.

## Building & Testing

Requires CMake >= 3.12 and a Fortran 2008 compiler (`gfortran`, `ifx`, `ifort`, `nvfortran`, or `flang`).

```bash
# Configure and build (Debug with full runtime checks)
cmake -B build -DCMAKE_BUILD_TYPE=Debug -DBUILD_TESTING=ON
cmake --build build

# Run test suite
ctest --test-dir build --output-on-failure

# Install
cmake --install build --prefix /usr/local
```

### Using in Your CMake Project

```cmake
find_package(fortran_string REQUIRED)
target_link_libraries(my_app PRIVATE fortran_string::fortran_string)
```

## Quick Start

```fortran
program demo
  use iso_fortran_env, only: r8 => real64
  use string, only: string_t
  implicit none

  type(string_t)              :: s, sep
  type(string_t), allocatable :: parts(:)
  real(r8)                    :: pi
  integer                     :: stat

  ! Construct from strings and numbers
  s = '  Hello, ' // string_t(3.14159_r8, 'f0.2') // ' Fortran!  '
  s = s%strip()
  print '(dt)', s%colorize(fg='bright_green', style='bold')

  ! Split & join
  sep = ', '
  parts = s%split()
  print '(dt)', sep%join(parts)

  ! Slicing (1-based, negative index, step)
  print '(dt)', s%slice(1, 5)        ! 'Hello'
  print '(dt)', s%slice(step=-1)     ! reversed

  ! Strict numeric parsing
  s = '3.1415926535'
  call s%to_number(pi, stat)
  if (stat == 0) print *, 'Parsed pi =', pi
end program demo
```

## API Overview

| Category | Procedures |
| :--- | :--- |
| **Constructors** | `string_t(char)`, `string_t(int8/16/32/64, [fmt])`, `string_t(real32/64/128, [decimal_width], [width])`, `string_t(real/complex, fmt, [width])`, `string_t(logical)` |
| **Operators** | `=`, `//`, `==`, `/=`, `<`, `<=`, `>`, `>=` (strict length-sensitive, `elemental`) |
| **Inspection** | `char()`, `value()`, `len()`, `len_trim()` |
| **Trim & Align** | `trim()`, `adjustl()`, `adjustr()`, `strip([chars])`, `lstrip([chars])`, `rstrip([chars])`, `ljust(w, [fill])`, `rjust(w, [fill])`, `center(w, [fill])` |
| **Transform** | `to_lower()`, `to_upper()`, `capitalize()`, `reverse()`, `repeat(n)`, `replace(old, new, [count])` |
| **Slice & Search** | `at(idx)`, `slice([start], [end], [step])`, `count(sub)`, `index(sub, [back])`, `contains(sub)`, `scan(set, [back])`, `verify(set, [back])`, `starts_with(pre, [start], [end])`, `ends_with(suf, [start], [end])` |
| **Split & Join** | `split([sep], [maxsplit])`, `join(items)` |
| **In-Place** | `append(other)`, `insert(pos, other)`, `erase(start, [end])` |
| **Predicates** | `is_empty()`, `is_blank()`, `is_digit()`, `is_alpha()`, `is_alnum()`, `is_lower()`, `is_upper()` |
| **Numeric Parsing** | `to_int([default])`, `to_int64([default])`, `to_real([default])`, `to_real64([default])`, `to_logical([default])`, `to_number(val, [stat])` |
| **DTIO** | `write(formatted)`, `read(formatted)`, `write(unformatted)`, `read(unformatted)` |
| **ANSI Styling** | `colorize([fg], [bg], [style])` |

## Project Layout

```text
src/
├── string.F90                        # Public entry-point module (`use string`)
├── string_type.F90                   # Type definition & submodule interfaces
└── submodules/
    ├── string_helpers.F90            # Private shared utilities
    ├── string_constructors.F90       # Constructors
    ├── string_operators.F90          # Assignment, concatenation & relational ops
    ├── string_methods.F90            # Text methods, slicing, split/join & mutators
    ├── string_predicates.F90         # Character classification predicates
    ├── string_numeric.F90            # Strict numeric & logical parsing
    ├── string_ansi.F90               # ANSI 16-color & style escape sequences
    └── string_io.F90                 # Formatted & unformatted DTIO
test/                                 # Zero-dependency CTest suite
```
