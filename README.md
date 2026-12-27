# Prime
A programming language designed for cryptography with built-in support for large integers and elliptic curves. Developed for [Professor Edwards'](http://www.cs.columbia.edu/~sedwards/) Programming Languages and Translators Class (COMS W4115) Spring '21 at Columbia University. Prime's compiler is primarily written in OCaml and uses LLVM to generate three address code.

[Prime Final Report](http://www.cs.columbia.edu/~sedwards/classes/2021/4115-spring/reports/PRIME.pdf)

The code was reviewed and updated in 2026: see the [2026 Update](#2026-update) and [Known Limitations](#known-limitations).

## Team Members and Roles:
- Nikhil Mehta - *Language Guru*
- Alex Liebeskind - *Project Manager*
- Thomas Tran - *Architect*
- Pedro B. T. Santos - *Tester*

# Setup
Prime runs in Professor Edwards' [Docker container](https://hub.docker.com/r/columbiasedwards/plt) (Ubuntu 18.04, OCaml 4.05, LLVM 6.0). Install [Docker](https://www.docker.com/), then run this from the root of the repository:
```
docker run --rm -it --platform linux/amd64 -v "$(pwd):/home/microc" -w=/home/microc columbiasedwards/plt
```
On a Mac, clone the repository outside folders that sync with iCloud, such as Documents and Desktop. iCloud can create duplicate build files that stop `make` from working.

On Windows, clone the repository and run these commands inside [WSL](https://learn.microsoft.com/en-us/windows/wsl/install).

These steps have only been tested on a Mac with an Apple chip. Other systems may need slightly different Docker commands or setup steps, which haven't been verified.

Run make to install the C GMP library, build prime.native, and run test suite.
```
make
```
To execute a single .pr file filename.pr use `test_file.sh`. Don't include `.pr` in the filename. Make sure to run make at the start of the docker session to install the C GMP library.
```
./test_file.sh filepath/filename
```
If there's a compiler error, the first message is the one to read.

For more, read the language tutorial and language reference manual in our [Final Report](http://www.cs.columbia.edu/~sedwards/classes/2021/4115-spring/reports/PRIME.pdf)

## Compiling a Program
`test_file.sh` deletes the compiled program after running it. To keep it, run the steps yourself after `make`. The compiler and the programs it makes are Linux files, so run them inside the container too.
```
./prime.native demos/rsa-short.pr > rsa-short.ll
llc -relocation-model=pic rsa-short.ll -o rsa-short.s
cc -o rsa-short rsa-short.s gmpfunc.c structs.c input.c -lgmp
./rsa-short
```
1. Prime's compiler checks the program and turns it into LLVM code.
2. LLVM's `llc` turns that into assembly.
3. `cc` links it with Prime's C code and the GMP library to make a program.
4. The last line runs it.

To see how the compiler reads a program, use `./prime.native -a` for the syntax tree, or `-s` for the tree after type checking. For example, `./prime.native -a demos/rsa-short.pr`.

## Demos
Run any of these with `test_file.sh`, for example `./test_file.sh demos/rsa`.
- `demos/dh`: Diffie-Hellman key exchange on an elliptic curve
- `demos/ecc`: adding, negating and multiplying points on an elliptic curve
- `demos/rsa`: encrypting and decrypting a message with RSA, showing each step
- `demos/rsa-short`: the same RSA example in fewer lines

# 2026 Update
In 2026, I (Nikhil) reviewed the original code, fixed 20 issues and grew the test suite from 73 tests to 104. This was done after the course, separately from the team's 2021 submission. Each commit describes the problem, the fix and its tests.

I used an SI assistant for this December 2026 update, and reviewed and approved each change myself.

- **Large integers:** `lint` math now works inside and after loops and `if` statements, and long loops no longer run out of stack. Fixed negative powers, `tolint` on negative numbers, `x = x`, and `&&` and `||` on very large values.
- **Points and curves:** fixed some additions that wrongly gave the point at infinity. Each point now keeps its own curve, curves can be passed to functions, and points can be multiplied by zero and negative numbers.
- **Faster point multiplication:** uses double-and-add, so 256-bit keys are practical. This was considered in 2021 but left out because of the project timeline.
- **Functions and variables:** global variables can be any type, and `return` works on both sides of an `if` and inside `for` loops.
- **Built-in functions:** fixed `decode` returning empty strings, `encode` writing past the end of its buffer for some characters, and `random` changing its seed variable.

**What behaves differently:** a function that might finish without returning a value is now a compiler error, except for `main`. If a function always returns but still gets this error, add a `return` at the end.

# Known Limitations
Prime is a class project, so don't use it to protect real data. Page numbers are PDF pages in the [Final Report](http://www.cs.columbia.edu/~sedwards/classes/2021/4115-spring/reports/PRIME.pdf), for limits that it covers.

## Security
- **Random numbers are predictable.** `random` isn't suitable for real keys, and with a seed of `0l` it repeats within the same second.
- **Timing can reveal information.** Point multiplication takes longer for some keys than for others.
- **Curves and points aren't checked.** The report leaves it to the user to choose a prime modulus and valid points (p. 9).

## Memory
- **Memory is never freed** while a program runs. Garbage collection was out of scope for the original project, and is left as future work.
- **Deep recursion can run out of stack.** Simple functions can go tens of thousands of calls deep, but one that does a lot of point math may only reach about 5,000.

## Numbers
- **`int` literals over 32 bits wrap around** with no warning. The report gives the valid range (p. 7).
- **Negative powers drop the fraction,** so `2l /\ -1` is 0 and `1l /\ -1` is 1. The report says they "truncate to zero" (p. 12). 0 to a negative power gives 0.
- **Dividing by zero** usually stops the program with a "Floating point exception". Dividing an `int` by a literal 0, as in `7 / 0` or `7 % 0`, gives a meaningless number instead.
- **A modular inverse that doesn't exist gives 0,** not an error. This is by design (p. 12).

## Points
- **Coordinates must be from 0 up to, but not including, the modulus** (p. 9). Prime doesn't check this: other values can compare as unequal, and two negative coordinates are treated as the point at infinity.
- **Adding points on different curves** is undefined (p. 12).

## Language
- **Using a variable before giving it a value** is undefined (p. 8 and 9). For a `lint` or `pt`, it can crash the program.
- **Functions can't return a `curve`.** The report calls this undefined and advises against it (p. 18).
- **Strings are ASCII only** (p. 8). Other characters give a compiler error.
- **`main` must return an `int`.** Prime doesn't check this, and other types can crash.
- **`&&` and `||` always evaluate both sides.**
- **Don't change a `lint` or `pt` in the same expression that reads it.** If `bump()` changes `g`, then `g + bump()` uses the new value of `g`. Copy it to another variable first.
- **Some names clash with the C code.** Don't name a function `sub` or after a C library function such as `malloc`, or name a global variable after a built-in function such as `decode`. Don't name any variable `sret`, which the compiler uses for results.

# Corrections to the Report
Some examples in the 2021 report don't match how Prime works:

| PDF page | The report says | Correction |
|---|---|---|
| 7 | The tutorial's point `[a, b] & c` | It isn't on its curve. Try `[2l, 2l] & [(5l, 12l) : 13l]` |
| 8 | `int foo;` in the `string` example | Should be `string foo;` |
| 10, 16, 17 | `print("...")` for strings | Use `prints("...")` |
| 10 | `if (baz)` with a `lint` | Conditions must be an `int`: `if (baz != 0l)` |
| 10 | Multiplying a point by a negative `lint` is undefined | Works since the 2026 update |
| 11 | `baz * 3l` adds `baz` four times | It adds `baz` three times |
| 11 | `three * baz`, with an `int` | Points can only be multiplied by a `lint`: `3l * baz` or `tolint(three) * baz` |
| 11 | `%` gives a positive remainder | It keeps the sign of the left side: `-7 % 3` is -1 |
| 12 | `bar /\ foo`, with an `int` base and `lint` power | The base must be a `lint` and the power an `int` |
| 14 | `three == 3` returns 0 | It returns 1 |
| 14 | `&&` and `\|\|` have equal precedence | `&&` goes first: `1 \|\| 0 && 0` is 1 |

# Development Stages

## Final Stage
`curve`s and `pt`s implemented along with elliptic curve arithmetic and operations. Support for functions and added return types.

## Rounding Out Ints and Lints Stage
Entire suite of operators for `int`s and `lint`s implemented, control flow.

## Lint Stage
At this point, we have implemented basic arithmetic operators for integers and large integers. Assignment operators are functional for integers, large integers, and strings.

## Hello World Stage
At this point, we have decided to limit our program to printing integers and strings. 
Return statements are also included.

### Developments:
Since the last milestone, we have: 
- Implemented reduced versions of lexer through to top-level using MicroC as a reference guide to structure.
- Left structures in place (commented) to iteratively add more features.
- Added Continuous integration for testing through CircleCI integration.
- Started regression and (semi)unit test suites

## Hello World:
The hello world program (or first Prime program) prints the integer 0. Files for compiling and running test_hello are included in /tests.
