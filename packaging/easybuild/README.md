# EasyBuild Packaging

This directory contains the repository-owned EasyBuild packaging support for
Fortran stdlib. It generates standard LP64 recipes for selected EasyBuild GCC and
Intel toolchains. The recipes are intended for review here and subsequent manual
submission to the central EasyBuild easyconfig repository.

The generator and template are maintained independently from EasyBuild's
upstream easyconfig files. The pinned EasyBuild checkout used by CI is only a
dependency index for availability and dry-run resolution; it is not used as a
source for the recipe text. The packaging files are covered by the MIT license
in `packaging/easybuild/LICENSE`.

## Generate Locally

From the repository root, run:

```sh
python3 packaging/easybuild/generate_easyconfig.py 0.8.1 \
    --toolchain GCC --toolchain-version 13.2.0 \
    --gcccore-version 13.2.0
```

The recipe is written to
`packaging/easybuild/recipes/Fortran-stdlib-0.8.1-GCC-13.2.0.eb`. GCC versions
are exact EasyBuild toolchain versions, not just major versions. Intel recipes
use EasyBuild common toolchain versions, for example:

```sh
python3 packaging/easybuild/generate_easyconfig.py 0.8.1 \
    --toolchain intel --toolchain-version 2024a \
    --gcccore-version 13.3.0 \
    --cmake-version 3.29.3 --ninja-version 1.12.1 \
    --fypp-version 3.2 --fypp-toolchain-version 13.2.0
```

The Intel recipe can use MKL for BLAS and LAPACK:

```sh
python3 packaging/easybuild/generate_easyconfig.py 0.8.1 \
    --toolchain intel --toolchain-version 2024a --blas-backend mkl \
    --gcccore-version 13.3.0 \
    --cmake-version 3.29.3 --ninja-version 1.12.1 \
    --fypp-version 3.2 --fypp-toolchain-version 13.2.0
```

This produces `Fortran-stdlib-0.8.1-intel-2024a-MKL.eb`. The recipe requests
CMake's `Intel10_64lp` MKL backend and requires both BLAS and LAPACK to be found,
so it cannot silently fall back to the bundled reference implementation.  For
`intel/2024a`, `CMake` 3.29.3 and `Ninja` 1.12.1 use `GCCcore/13.3.0`.  The pinned
EasyBuild repository provides the preprocessor as `fypp/3.2` under
`GCCcore/13.2.0`, so the recipe uses that exact dependency.

The source archive is downloaded and its SHA256 checksum is inserted into the
recipe. The generator verifies that the archive's `VERSION` file matches the
requested version and does not overwrite an existing recipe unless `--force` is
used.

## CI Workflow

`.github/workflows/ci_easybuild.yml` runs for version tags matching
`vMAJOR.MINOR.PATCH` and can also be started manually with a version input. It
generates and checks one recipe for each configured EasyBuild GCC and Intel
toolchain and uploads them as workflow artifacts. It does not create commits or
pull requests, and does not require credentials for, or modify,
`easybuilders/easybuild-easyconfigs`.

Each matrix job uploads its recipe separately. The `collect` job also uploads a
combined artifact named `Fortran-stdlib-<version>-easybuild` containing all
validated recipes. Download the combined artifact from the workflow run when a
recipe is needed for review or manual submission to EasyBuild. Artifacts follow
the repository's configured GitHub Actions retention policy.

CI checks each recipe with `eb --check-contrib` and performs an EasyBuild
`--dry-run --robot` dependency resolution using a pinned revision of the
`easybuilders/easybuild-easyconfigs` repository. 

## Recipe Policy

The recipes use `CMakeNinja`, shared libraries, and GCCcore-qualified build
dependencies on `CMake`, `Ninja`, and `fypp`. They install Fortran module files
directly under `include/`.  GCC recipes use the bundled reference BLAS/LAPACK. The
Intel variant explicitly uses MKL with the LP64 interface. ILP64, extended
precision, and quadruple precision remain disabled.

The CI validates Intel EasyConfig metadata, but an actual Intel build requires an
Intel-capable runner and access to the relevant EasyBuild dependencies.
