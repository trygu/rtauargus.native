R release: one self-contained `rtauargus.native` package per
platform. The native tauargus-engine binding is now bundled
inside the package (built from the pinned tauargus-engine
submodule); the separate `tauargusengine` package is no
longer released. `rtauargus.native::tauargus_engine_meta()`
reports the exact engine SHA and HiGHS version this build
came from.

The engine runs in process. No separate Tau-Argus executable, executable
path or external solver configuration is required. The assembled package
uses EUPL-1.2 and retains the original component notices in `LICENSES` and
`COPYRIGHTS`. Its R package version combines the imported INSEE version
with the native release version; the release tag identifies the native version.

What's new in 0.8.8:

- `run_arb()` no longer rejects the special cost codes `-1`, `-2` and
  `-3` (e.g. `micro_rtauargus(cost_var = "-1")`) as missing metadata
  variables; the engine interprets them as special cost values.
- Imported from upstream: `TAUARGUS_EXE` / `.Renviron` and
  `set_tauargus_exe()` / `get_tauargus_exe()` replace the hard-coded
  Tau-Argus location. The engine runs batches in process, so the
  executable location is kept for backward compatibility only.

What's new in 0.9.0:

- Solver upgraded to HiGHS 1.16.1: faster suppression runs, and
  MIP results closer to legacy tau-ARGUS. Some workloads may pick
  a different (equally optimal) solution than 0.8.8.
- Engine fix: solution and basis queries now zero-fill when the
  solver returns no solution or basis, instead of reading
  uninitialized memory. Published output is unchanged.

What's new in 0.9.1:

- Engine fix: MOD with MinFreq enabled now protects the combined
  contribution of two non-singleton frequency-unsafe cells in a
  row by suppressing the needed secondary cells (upstream tauhitas
  issue #307).

Install from this release (prebuilt, no compiler; R @RVERSION@):

Windows:

    install.packages(
      "https://github.com/trygu/rtauargus.native/releases/download/@TAG@/rtauargus.native_@RVER@.zip",
      repos = NULL, type = "binary")
    library(rtauargus.native)

The Windows binary follows the CRAN file name form
`rtauargus.native_<version>.zip`: R's zip installer derives the
package directory from the file name, so a platform-suffixed name
would install the package under the wrong directory. The 0.5.6
Windows asset is unusable (a plain tarball mislabeled as a
`.zip`); use this release or the source tarball instead.

macOS (Apple silicon):

    install.packages(
      "https://github.com/trygu/rtauargus.native/releases/download/@TAG@/rtauargus.native_@RVER@_r@RVERSION@_macos-arm64.tar.gz",
      repos = NULL, type = "binary")
    library(rtauargus.native)

Linux:

    install.packages(
      "https://github.com/trygu/rtauargus.native/releases/download/@TAG@/rtauargus.native_@RVER@_r@RVERSION@_linux-x86_64.tar.gz",
      repos = NULL)
    library(rtauargus.native)

`type = "binary"` is only supported on Windows and macOS. On
Linux the prebuilt tarball installs as a source package, so the
argument is omitted.

The CRAN dependencies install from CRAN as usual (on Linux they
compile from source):

    install.packages(c("purrr", "dplyr", "tidyr", "data.table",
                       "gdata", "stringr", "rlang", "zoo",
                       "sdcHierarchies", "igraph", "lifecycle"))

The source tarball builds HiGHS and the engine at install
time (CMake >= 3.16 and an R-compatible C++17 compiler required) and
installs on any platform.
