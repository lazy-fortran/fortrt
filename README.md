# fortrt

Runtime library for Fortran compilers, written in Fortran, under the MIT license. It contains what a translated Fortran program needs
and the language itself does not translate to machine instructions: text of numbers, operations on strings, formats, files and units,
memory, `stop`, `matmul`. Nothing is implemented yet.

```text
Fortran programs          C programs translated by ffc
      |                             |
      |                       c/: functions of the C standard, bind(C)
      |                             |
      +----------> src/ <-----------+
                      |
             system/: Linux, C library, WebAssembly, FortOS
```

## Users

- [ffc](https://github.com/lazy-fortran/ffc) uses it as its runtime library. ffc itself needs only FortFront to be built, so there is no circle.
- [fortstd](https://github.com/lazy-fortran/fortstd) and other programs call its modules directly, with every compiler.
- Adapters replace functions of the vendor library in programs translated by gfortran, Flang and LFortran.

## Rules

- It depends on nothing. It never uses fortstd, and a function exists in one of the two only: what the language defines is here, everything beyond it in fortstd.
- `src/` works on memory of the caller, without state, input, output or C library. State exists only in units, memory and `stop`.
- System functions stand in one small module for each system.
- `c/` is a thin interface to the same code, for programs without another C library.
- All logic is in Fortran. Functions of C and UNIX are called and offered through `bind(C)`, and `src/` and `system/` contain no C. C remains in
  `c/` for the headers and for the few functions with a variable number of arguments, such as `printf`, which only pass their arguments on.
  Assembly remains for `setjmp` and `longjmp`.
- What exists for several types or kinds is written once as a [fortplate](https://github.com/lazy-fortran/fortplate) template. The expanded files are
  committed, so building needs no extra tool.
- Interfaces of vendor libraries are taken from public sources, documentation and our own translated programs. No code is copied from them, and
  binaries are not disassembled. There are no adapters for ifx and the classic nvfortran: their programs call the modules.
- Every result is correctly rounded, and speed is measured against the vendor libraries.

## Order

1. Text of numbers, from `fortstd_number`, which then passes on this module.
2. Strings, memory and `stop` for the Fortran mode of ffc.
3. Formats, files and units.
4. The C interface, which replaces the library in C inside ffc file by file.
5. Adapters for gfortran, Flang and LFortran.
