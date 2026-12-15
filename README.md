[![MIT workflow](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/license/mit/ "View MIT license")
[![Latest Release](https://img.shields.io/github/v/release/nedtaylor/coreutils?sort=semver)](https://github.com/nedtaylor/coreutils/releases "View on GitHub")
[![Build tools](https://img.shields.io/badge/build%20tools-fpm%20%C2%B7%20cmake%20%C2%B7%20spack-2787ad)](#build-tools)
[![Compilers](https://img.shields.io/badge/compilers-gfortran%20%C2%B7%20ifx%20%C2%B7%20flang%20%C2%B7%20lfortran-2ea44f)](#compilers)

# coreutils

by Ned Thaddeus Taylor

coreutils is a Fortran library that provides some core utilities.

---

coreutils is distributed with the following directories:

| Directory | Description |
|---|---|
|  _src/_ |      Source code  |
|  _test/_  |    A set of unit test programs to check functionality of the library works after compilation |


Documentation
-----

The library has a compilable documentation this can be accessed with the [FORD (FORtran Documenter)](https://forddocs.readthedocs.io/en/stable/) tool.
The documentation can be compiled using the following terminal command in the root directory of the repository:

```
  ford ford.md
```

This will generate the `doc/html` directory, inside which, you will find `index.html`.
By opening this file in a browser window, you will be able to view a nagivable documentation.


Setup
-----

The coreutils library can be obtained from the git repository.
Use the following commands to get started:

```
  git clone https://github.com/nedtaylor/coreutils.git
  cd coreutils
```


### Dependencies

<a id="build-tools"></a>
The library has the following dependencies
- A Fortran compiler (compatible with Fortran 2018 or later)
- [fpm](https://github.com/fortran-lang/fpm) or [CMake](https://cmake.org) for building the library

<a id="compilers"></a>
The library has been developed and tested using the following compilers:
- [gfortran](https://gcc.gnu.org/) (gcc 16.2.0, 15.2.0, 14.3.0)
- [ifx](https://www.intel.com/content/www/us/en/developer/tools/oneapi/fortran-compiler.html) (IntelLLVM 2026.2.0, 2026.1.1, 2025.3.2)
- [flang](https://flang.llvm.org/) (Flang 23.1.7, 22.1.1)
- [lfortran](https://lfortran.org/) (LFortran 0.70.1)


### Building with fpm

The library is set up to work with the Fortran Package Manager (fpm).

Run the following command in the repository main directory:
```
  fpm build --profile release
```

#### Testing with fpm

To check whether coreutils has installed correctly and that the compilation works as expected, the following command can be run:
```
  fpm test
```

This runs a set of test programs (found within the test/ directory) to ensure the expected output occurs when layers and networks are set up.


Developers
----------
- Ned Thaddeus Taylor

Contributing
------------

Please note that this project adheres to the [Contributing Guide](CONTRIBUTING.md). If you want to contribute to this project, please first read through the guide.


License
-------
This work is licensed under an [MIT license](https://opensource.org/license/mit/).
