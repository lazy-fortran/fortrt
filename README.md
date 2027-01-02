# fortrt

Runtime library for Fortran compilers, written in Fortran, under the MIT license. It contains what a translated Fortran program needs
and the language itself does not translate to machine instructions: text of numbers, operations on strings, formats, files and units,
memory, `stop`, `matmul`, `exp`, `sin`.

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

## Content

| Module | Content |
|---|---|
| [fortrt_number](src/fortrt_number.f90) | integers and reals as text with the fewest digits or a given number of them, and text as number. Always correctly rounded |
| [fortrt_elementary](src/fortrt_elementary.f90) | `exp`, `log`, `sin`, `cos`, `x**y` and `x**n` for `real32` and `real64`. Always correctly rounded, so with the same bits on every processor |
| [fortrt_fast](src/fortrt_fast.f90) | 19 elementary functions for `real64`, among them `x**y`, with an error below one unit in the last place, for compilers with FMA that write them in place of a call and take several numbers at once. Their numbers come from [make_fast_series](tools/make_fast_series.f90) and [make_fast_tables](tools/make_fast_tables.f90) |
| [fortrt_short](src/fortrt_short.f90) | 14 elementary functions for `real32` that calculate only with `real32`, with errors below one unit in the last place, twice as fast in loops as those with `real64` |
| [fortrt_many_digits](src/fortrt_many_digits.f90) | the same functions with integers of up to 560 bits, for the cases that are too close to call |
| [fortrt_mathematics](src/fortrt_mathematics.f90), [fortrt_pairs](src/fortrt_pairs.f90) | the other real functions of the standard from `tan` to `erfc_scaled`, correctly rounded except the Bessel functions (error up to 5.5 units in the last place) |
| [fortrt_complex](src/fortrt_complex.f90) | functions of complex numbers, error up to 5 units in the last place of the larger part |
| [fortrt_model](src/fortrt_model.f90) | parts and neighbours of real numbers, bit patterns, choice of kinds |
| [fortrt_strings](src/fortrt_strings.f90) | assignment, comparison, `index` and `len_trim` for texts of any length |
| [fortrt_stop](src/fortrt_stop.f90) | message and end of the program after an error |
| [fortrt_intrinsics](src/fortrt_intrinsics.f90) | intrinsic functions for bits and texts, between reals and integers, `mod`, powers of integers |
| [fortrt_edit](src/fortrt_edit.f90) | numbers as the edit descriptors of a format show them |
| [fortrt_boxes](src/fortrt_boxes.f90), [fortrt_temporaries](src/fortrt_temporaries.f90) | array descriptors as in `ISO_Fortran_binding.h`, memory for values of expressions |
| [fortrt_products](src/fortrt_products.f90) | `matmul` for large real matrices, in blocks that the nearest caches hold. Each sum gets its products one after the other |
| [fortrt_shapes](src/fortrt_shapes.f90) | `reshape`, `transpose`, `spread`, `pack`, `unpack`, `cshift`, `eoshift` for elements of any type |
| [fortrt_ieee](src/fortrt_ieee.f90) | the procedures of `ieee_exceptions` and `ieee_arithmetic`. Only for programs of ffc |
| [fortrt_random](src/fortrt_random.f90), [fortrt_clock](src/fortrt_clock.f90), [fortrt_command](src/fortrt_command.f90) | random numbers, time, command line, environment and other programs. Only for programs of ffc |
| [fortrt_descriptors](src/fortrt_descriptors.f90) | the functions of `ISO_Fortran_binding.h` for C, such as `CFI_establish` |
| [fortrt_gnu](src/fortrt_gnu.f90) | intrinsic procedures of the dialect `gnu`, as defined in the [standard](https://github.com/lazy-fortran/standard/blob/main/docs/gnu.md). Only for programs of ffc |
| [fortrt_threads](src/fortrt_threads.f90), [fortrt_omp_lib](src/fortrt_omp_lib.f90) | teams of threads that share loops and wait for each other, and the module `omp_lib`. A task runs at once in the thread that meets it. [fortrt_omp_external](src/fortrt_omp_external.f90) has the same procedures for programs without the module. Only for programs of ffc |
| [fortrt_images](src/fortrt_images.f90) | atomic subroutines and inquiries of a program with one image |
| [fortrt_transfer](src/fortrt_transfer.f90), [fortrt_format_rules](src/fortrt_format_rules.f90), [fortrt_units](src/fortrt_units.f90), [fortrt_system](src/fortrt_system.f90) | `read`, `write`, `open`, `inquire` and so on, files and units, system calls of Linux. Only for programs of ffc, which supplies the memory and the system call |
| [macos/fortrt_linux_calls](macos/fortrt_linux_calls.f90) | the calls of Linux that `fortrt_system` and other modules use, done by the C library of macOS |
| [c](c) | C library for programs that the [C mode](https://github.com/lazy-fortran/ffc/blob/main/docs/c.md) of ffc translates: files of an archive in memory, formatted output, memory, texts, sorting. Enough for GCC 4.0.4 and binutils 2.17. Still in C, tested by `make test-c` in ffc. Neither fpm nor CMake builds it. [c/linux](c/linux) instead of `start.c` and `files.c` uses files, processes, signals and the terminal of Linux, for programs in the Linux layer of FortOS |

Time for one `real64`, gfortran 16.2 `-O3`, one core of an AMD Ryzen 9 5950X, all bit patterns drawn equally:

| | fortrt | gfortran's library |
|---|---|---|
| to text | 75 ns | 830 ns |
| from text | 40 ns | 530 ns |

Time for one value, `-O2`, compared with the C library of the system, whose results can be wrong in the last bit:

| | Ryzen 9 5950X | glibc 2.44 | Apple M3 Ultra | macOS |
|---|---|---|---|---|
| `exp`, `real64` | 11 ns | 3 ns | 4 ns | 2 ns |
| `log`, `real64` | 12 ns | 3 ns | 5 ns | 2 ns |
| `sin`, `real64` | 16 ns | 9 ns | 8 ns | 2 ns |
| `x**y`, `real64` | 37 ns | 8 ns | 17 ns | 5 ns |
| `exp`, `real32` | 8 ns | 3 ns | 2 ns | 1 ns |
| `sin`, `real32` | 9 ns | 4 ns | 4 ns | 2 ns |

## Elementary functions

A function subtracts the nearest entry of a table and takes a short polynomial for the rest. The sum of both is kept in two numbers with a known
error. If that error cannot change the rounding, the result is done, otherwise integers with more digits decide.

The methods are published: the test of the error by A. Ziv (1991), the tables by P. T. P. Tang (1989), exact products by G. W. Veltkamp and
T. J. Dekker (1971), the reduction of large angles by M. H. Payne and R. N. Hanek (1983). The code is our own.
[fortsym](https://github.com/lazy-fortran/fortsym) writes the polynomials with a bound of their rounding error, and `tools/` calculates the tables.

`exp` and `log` for `real32` were compared with MPFR and glibc for all 2^32 arguments, `sin` and `cos` for all below 2^20.
For `real64` and for powers there were some million random arguments and those among 10^8 whose results are closest to the middle of two numbers.

## Test

```sh
fpm test && fpm test --profile release
```

Numbers are compared with `strtod` of the C library and with the formatted output of the compiler, texts and formats with those of the compiler, elementary functions with recorded
values of MPFR. Both profiles matter: an
optimising compiler may use that integers never overflow.

## Rules

- It depends on nothing. It never uses fortstd, and a function exists in one of the two only: what the language defines is here, everything beyond it in fortstd.
- `src/` works without C library. State exists only in units, temporaries, memory and `stop`, everything else works on memory of the caller.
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

Each part first works and is then made fast.

1. Text of numbers and strings: done. `fortstd_number` passes on the module for numbers.
2. Memory in Fortran for the Fortran mode of ffc.
3. Formats, files and units: done for Linux without `namelist`, asynchronous and derived type transfer.
4. The C interface in Fortran. It replaces the files in `c/` one by one: first `text.c`, `memory.c` and `sort.c`, then the numbers, last files and `printf`.
   ffc first has to put C and Fortran modules into one program. Done when `c/` holds headers and variable arguments only, and GCC built with it is unchanged.
5. Adapters for gfortran, Flang and LFortran.
6. OpenMP: teams, loops, sections, reductions, locks, `ordered` and `threadprivate` are done in Fortran. Open are tasks that wait for a free
   thread, `atomic` without the common lock, and the names of LLVM's library, so that the same program runs with either. GPUs are step 8.
   Conditions for FortOS: a thread sleeps on an aligned 32-bit number of its own process, only while that has the expected value, and may wake
   without a reason. Barriers work without a time limit. There is at most one thread per core. With one core a region runs in its caller.
7. Variants for the vector instructions of each processor, generated in Fortran by [fortgen](https://github.com/lazy-fortran/fortgen) and
   [fortsym](https://github.com/lazy-fortran/fortsym), where a measurement shows a gain: search in texts, groups of digits, `matmul`, sums.
8. GPUs, step G3 of [fortback](https://github.com/lazy-fortran/fortback/blob/main/PLAN.md#graphics-processors): list devices, place and copy memory, start a kernel, wait. `do concurrent`, OpenMP `target` and `fortrt_openacc` call the same operations. Three parts:
   - the operations, without the name of a card or a system
   - one file for each family of cards, which writes its commands: start of a kernel, copy, number at the end
   - one adapter for each system, beside the present ones for files and clocks: memory that the GPU sees, submission, waiting. That for Linux uses the driver of the system.
     The one for FortOS follows the description of its GPU service, sends messages and needs no source of FortOS.

   Copying comes first on NVIDIA cards, since it needs no kernel: a queue, a copy, a number at the end.

   Done when a program that adds two arrays runs on Linux, and the same operations pass with an adapter that only records what it gets.
