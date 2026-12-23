import Tabs from '@theme/Tabs';
import TabItem from '@theme/TabItem';

# PWR090: Avoid using compiler-specific Fortran libraries

### Issue

Using compiler-specific libraries, such as Intel Fortran's `ifport`,
compromises the portability and consistency of code across different
development environments.

### Actions

Refactor the code to replace dependencies on compiler-specific libraries with
standard-compliant Fortran code. The specific steps for refactoring will depend
on each particular scenario. Generally speaking, follow these steps in order:

1. **Turn on strict checks in the compiler:** Use `implicit none (type,
   external)` (see [PWR007](../PWR007/README.md)), and compile with
   standard-conformance and warning flags (e.g., `gfortran`'s `-std=f2018
   -Wall` or `ifx`'s `-stand f18 -warn all`). Without these checks, the next
   steps may falsely succeed.

2. **Remove the library's `use` or `include` statement:** If the code still
   compiles without errors, the library was not needed; for example, it could
   have provided a procedure that is now part of the Fortran standard. Any
   reported problems point to calls that depend on the library and cannot be
   resolved, or that now fall back to non-standard compiler extensions (see
   [PWR075](../PWR075/README.md)).

3. **Replace the problematic calls with standard Fortran:** Using standard
   intrinsic procedures or modules.  The **Alternatives** section below lists
   common replacements.

4. **Isolate what cannot be replaced:** Some vendor-specific utilities may not
   have a standard equivalent, requiring a more complex replacement approach
   that may not be carried out immediately. Prefer encapsulating such cases in
   a dedicated module to keep the library's inclusion contained, instead of
   spreading it across the codebase.

### Relevance

Fortran compiler vendors often ship proprietary libraries to expose additional
utilities. Some examples include interfaces for cross-platform interaction with
the operating system, or legacy routines that predate equivalent features in
the Fortran standard. While vendor libraries can be convenient for programmers,
they also tie the codebase to a specific compiler ecosystem.

The main consequence is that the codebase stops being portable across other
vendors' compilers, because the required proprietary libraries do not exist
there. And even within the same vendor, since proprietary libraries are not
regulated by the Fortran standard, their behavior can vary across compiler
versions or operating systems, complicating maintenance. Ultimately, code that
depends on compiler-specific libraries cannot be guaranteed to be portable and
consistent across different development environments.

This is particularly problematic when working with legacy code. If the code
relies on proprietary library from a compiler version that is no longer
supported or available, developers are forced to port the code to a new
environments, further complicating the already challenging task of maintaining
legacy code.

### Code examples

#### Intel Fortran's `ifport`

Consider the following program, which reads an environment variable using
`getenvqq` from Intel's `ifport` module:

```fortran
! example.f90
program example
  use ifport
  implicit none

  character(len=256) :: homeDir
  integer :: length

  length = getenvqq("HOME", homeDir)
  if (length > 0) then
    print *, "HOME = ", trim(homeDir)
  end if
end program example
```

This code compiles and runs with Intel's `ifx` compiler because `ifport` is
bundled with the Intel toolchain:

```txt
$ ifx --version
ifx (IFX) 2026.3.0 20261206
$ ifx example.f90 -o example
$ ./example 
 HOME = /home/user
```

However, other compilers, such as LLVM's `flang` or GNU's `gfortran`, cannot
compile the file because the proprietary `ifport` module does not exist:

```txt
$ gfortran --version
GNU Fortran (GCC) 16.2.1 20261029 (Red Hat 16.2.1-3)
$ gfortran example.f90 -o example
example.f90:4:7:

    4 |   use ifport
      |       1
Fatal Error: Cannot open module file ‘ifport.mod’ for reading at (1): No such file or directory
compilation terminated.
```

To make the code portable, we can remove `use ifport` and replace `getenvqq`
with the standard intrinsic subroutine `get_environment_variable` (Fortran 2003
and later):

```fortran
! solution.f90
program solution
  implicit none

  character(len=256) :: homeDir
  integer :: length, status

  call get_environment_variable("HOME", homeDir, length, status)
  if (status == 0 .and. length > 0) then
    print *, "HOME = ", trim(homeDir)
  end if
end program solution
```

The refactored program can now compile and run with any standard-compliant
Fortran compiler:

```txt
$ gfortran solution.f90 -o solution
$ ./solution
 HOME = /home/user
```

### Alternatives to compiler-specific libraries

The following tables list common procedures from compiler-specific Fortran
libraries alongside their standard Fortran equivalents. These tables are
expected to grow as more examples are documented in PWR090.

<Tabs>

<TabItem value="Intel ifport/iflport">

| Intel `ifport/iflport` Procedure          | Fortran Standard                              |
|-------------------------------------------|-----------------------------------------------|
| To read environment variables: `getenvqq` | Use `get_environment_variable` (Fortran 2003) |

</TabItem>

</Tabs>

### Related resources

- [PWR090
  examples](https://github.com/codee-com/open-catalog/tree/main/Checks/PWR090/)

- [PWR007](../PWR007/README.md)

- [PWR075](../PWR075/README.md)

### References

- ["Library Modules and Runtime Library
Routines"](https://www.intel.com/content/www/us/en/docs/fortran-compiler/developer-guide-reference/2026-2/library-modules-and-runtime-library-routines.html),
Intel Corporation. [last checked Dec. 2026]

- ["Portability
Routines"](https://www.intel.com/content/www/us/en/docs/fortran-compiler/developer-guide-reference/2026-2/portability-routines.html),
Intel Corporation. [last checked Dec. 2026]
