"""Regression tests for loading the mysql-work shell configuration."""

import unittest

from mysql_work_test_utils import run_sourced_zsh

# Sources SCRIPT for macOS and opens a loop over every MySQL configuration:
# $name names its array and $args holds its elements. The body must add `done`.
EACH_CONFIGURATION = r"""
set -eu
OSTYPE=darwin
source "$1"
for name in ${(ok)parameters[(I)(MY|FB|PS)[0-9][0-9][0-9]*]}; do
    [[ $name == MY8030_MAX_CORE_DUMP_FLAGS ]] && continue
    args=("${(@P)name}")
"""


class MysqlWorkStartupTest(unittest.TestCase):
    """Check what loading the rc file costs and does, re-sourcing included."""

    def test_missing_homebrew_fails_with_a_diagnostic(self):
        """An absent command must not become a nounset error during startup."""
        result = run_sourced_zsh(
            'OSTYPE=darwin; path=(); source "$1"',
            "mysql-missing-brew-test",
        )
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (1, "", "brew not found on PATH\n"),
        )

    def test_missing_build_defaults_fails_with_a_diagnostic(self):
        """Startup must stop when the build defaults function is not linked."""
        result = run_sourced_zsh('fpath=(); source "$1"', "mysql-missing-defaults-test")
        self.assertEqual((result.returncode, result.stdout), (1, ""))
        self.assertIn(
            "mysql_export_build_defaults: function definition file not found",
            result.stderr,
        )

    def test_platform_startup_forks_nothing(self):
        """Every platform branch starts up without a process: forks fail here."""
        for ostype, cputype, prefix, expected in (
            (
                "darwin26.0",
                "arm64",
                "/opt/homebrew",
                [
                    "-DROCKSDB_BUILD_ARCH=armv8.1-a+crypto",
                    "-DCMAKE_C_COMPILER=/opt/homebrew/opt/llvm/bin/clang",
                ],
            ),
            (
                "darwin26.0",
                "x86_64",
                "/usr/local",
                [
                    "-DCMAKE_C_COMPILER=/usr/local/opt/llvm/bin/clang",
                ],
            ),
            (
                "linux-gnu",
                "aarch64",
                "/unused",
                [
                    "-DROCKSDB_BUILD_ARCH=armv8.1-a+crypto",
                    "-DCMAKE_C_COMPILER=clang",
                ],
            ),
            (
                "linux-gnu",
                "x86_64",
                "/unused",
                [
                    "-DCMAKE_C_COMPILER=clang",
                ],
            ),
        ):
            with self.subTest(ostype=ostype, cputype=cputype):
                result = run_sourced_zsh(
                    r"""
set -eu
OSTYPE=$2 CPUTYPE=$3
commands[brew]=$4/bin/brew
brew() { print -u2 'unexpected brew invocation'; return 1; }
arch() { print -u2 'unexpected arch invocation'; return 1; }
ulimit -u 1
source "$1"
print -rl -- "${(@M)FB8036:#-DROCKSDB_BUILD_ARCH=*}" "$MYCLANG[1]"
""",
                    "mysql-platform-test",
                    ostype,
                    cputype,
                    prefix,
                )
                self.assertEqual(
                    (result.returncode, result.stdout.splitlines(), result.stderr),
                    (0, expected, ""),
                )

    def test_every_mysql_configuration_sets_c_flags(self):
        """Empty C flags clear cached flags when a workaround range shrinks."""
        result = run_sourced_zsh(
            EACH_CONFIGURATION + r"""
    c_flags=("${(@M)args:#-DCMAKE_C_FLAGS=*}")
    [[ ${#c_flags} == 1 ]] || { print -u2 -- "$name: ${#c_flags} C flags"; exit 1; }
done
print -r -- ${MY8046[(r)-DCMAKE_C_FLAGS=*]}
print -r -- ${MY26100[(r)-DCMAKE_C_FLAGS=*]}
""",
            "mysql-c-flags-test",
        )
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (0, "-DCMAKE_C_FLAGS=-Wno-unknown-warning-option\n-DCMAKE_C_FLAGS=\n", ""),
        )

    def test_macos_pins_openssl_11_through_8028(self):
        """Check the first and last pinned presets and the next release."""
        for cpu, prefix in (("x86_64", "/usr/local"), ("arm64", "/opt/homebrew")):
            with self.subTest(cpu=cpu):
                result = run_sourced_zsh(
                    r"""
set -eu
OSTYPE=darwin CPUTYPE=$2
commands[brew]=$3/bin/brew
source "$1"
for preset in MY8018 MY8028D MY8029D; do
    flags=("${(@P)preset}")
    print -r -- "${(@M)flags:#-DWITH_SSL=*}"
done
""",
                    "mysql-openssl-test",
                    cpu,
                    prefix,
                )
                pin = f"-DWITH_SSL={prefix}/opt/openssl@1.1"
                self.assertEqual(
                    (result.returncode, result.stdout.splitlines(), result.stderr),
                    (0, [pin, pin, ""], ""),
                )

    def test_no_configuration_mutes_unknown_warnings_in_cxx_probes(self):
        """CMake's warning probes compile with CMAKE_CXX_FLAGS alone."""
        result = run_sourced_zsh(
            EACH_CONFIGURATION + r"""
    cxx_flags=("${(@M)args:#-DCMAKE_CXX_FLAGS=*}")
    [[ ${#cxx_flags} == 1 && $cxx_flags[1] != *-Wno-unknown-warning-option* ]] ||
        print -r -- "$name"
done
""",
            "mysql-cxx-probe-flags-test",
        )
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))

    def test_serialization_documentation_workaround(self):
        """The C++ presets cover the LLVM 23 @tparam site on both platforms."""
        affected = ("MY830", "MY840", "MY846", "MY849", "MY930", "MY960")
        presets = ("MY820", *affected, "MY970")
        for platform in ("darwin", "linux-gnu"):
            with self.subTest(platform=platform):
                result = run_sourced_zsh(
                    r"""
set -eu
OSTYPE=$2
source "$1"
shift 2
for preset in "$@"; do
    args=("${(@P)preset}")
    print -r -- "${args[(r)-DCMAKE_CXX_FLAGS=*]}"
done
""",
                    "mysql-documentation-test",
                    platform,
                    *presets,
                )
                self.assertEqual((result.returncode, result.stderr), (0, ""))
                for preset, flags in zip(
                    presets, result.stdout.splitlines(), strict=True
                ):
                    options = flags.split("=", 1)[1].split()
                    self.assertEqual(
                        options.count("-Wno-documentation"), preset in affected, preset
                    )

    def test_macos_clang_workarounds_at_range_bounds(self):
        """Check which C++ flag variables carry each Clang workaround.

        The compatibility flag and the options that need it stay out of
        CMAKE_CXX_FLAGS, which CMake's warning probes use.
        """
        presets = (
            "MY8031D",
            "MY8032",
            "MY8034",
            "MY8035",
            "MY8043",
            "MY8044",
            "MY8045",
            "MY8046",
            "MY8413",
            "MY900",
            "MY901",
            "MY910",
            "MY940",
            "MY950",
        )
        result = run_sourced_zsh(
            r"""
set -eu
OSTYPE=darwin
source "$1"
shift
for preset in "$@"; do
    args=("${(@P)preset}")
    for arg in "${(@M)args:#-DCMAKE_C*_FLAGS*=*}"; do
        print -r -- "$preset ${arg#-DCMAKE_}"
    done
done
""",
            "mysql-clang-warning-test",
            *presets,
        )
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        flags = dict(line.split("=", 1) for line in result.stdout.splitlines())
        for preset in presets:
            covered = preset not in ("MY8031D", "MY950")
            self.assertEqual(
                flags[f"{preset} C_FLAGS"].split().count("-Wno-unknown-warning-option"),
                preset in ("MY8046", "MY8413"),
                preset,
            )
            for kind in ("CXX_FLAGS", "CXX_FLAGS_DEBUG", "CXX_FLAGS_RELEASE"):
                with self.subTest(preset=preset, kind=kind):
                    options = flags[f"{preset} {kind}"].split()
                    # The only check that cxx_release reaches _RELEASE alone.
                    self.assertEqual(
                        options.count("-Wno-nonnull"),
                        kind == "CXX_FLAGS_RELEASE" and preset != "MY8031D",
                    )
                    for warning in (
                        "-Wno-unknown-warning-option",
                        "-Wno-uninitialized-const-pointer",
                        "-Wno-unnecessary-virtual-specifier",
                    ):
                        self.assertEqual(
                            options.count(warning), covered and kind != "CXX_FLAGS"
                        )
                    self.assertEqual(
                        options.count("-Wno-invalid-specialization"),
                        preset in ("MY8044", "MY8045", "MY8046")
                        and kind != "CXX_FLAGS",
                    )
                    self.assertEqual(
                        options.count("-Wno-conditional-uninitialized"),
                        covered and preset not in ("MY900", "MY901"),
                    )
                    self.assertEqual(
                        options.count("-Wno-deprecated-copy-with-dtor"),
                        preset in ("MY8032", "MY8034") and kind != "CXX_FLAGS",
                    )
                    self.assertEqual(
                        options.count("-Wno-unused-but-set-variable"),
                        preset != "MY8031D"
                        and (preset == "MY950" or kind != "CXX_FLAGS"),
                    )

    def test_only_8026_debug_builds_disable_debug_extname(self):
        """The 8.0.26 debug option reaches its debug builds and no other."""
        result = run_sourced_zsh(
            EACH_CONFIGURATION + r"""
    matches=("${(@M)args:#-DDEBUG_EXTNAME=OFF}")
    if (( ${#matches} )); then
        print -r -- "$name ${#matches}"
    fi
done
""",
            "mysql-debug-extname-test",
        )
        self.assertEqual(
            (result.returncode, result.stdout.splitlines(), result.stderr),
            (0, ["FB8026D 1", "MY8026D 1"], ""),
        )

    def test_unknown_build_type_is_reported_and_skipped(self):
        """An unknown build type defines no array in place of a sibling."""
        for build_types, defined in (
            (("debug", "unknown"), ["MY99900D"]),
            (("unknown",), []),
        ):
            with self.subTest(build_types=build_types):
                result = run_sourced_zsh(
                    r"""
set -eu
source "$1"
shift
typeset -a myd=(-DDEBUG_MARK)
mysql_export_version 999.0.0 "$@"
for name in ${(ok)parameters[(I)MY99900*]}; do
    print -r -- "$name"
done
""",
                    "mysql-build-type-test",
                    *build_types,
                )
                self.assertEqual(
                    (result.returncode, result.stdout.splitlines(), result.stderr),
                    (
                        0,
                        defined,
                        (
                            "Invalid build type unknown."
                            " Can be one of debug, release, benchmark\n"
                        ),
                    ),
                )

    def test_second_source_is_silent(self):
        """Top-level code must tolerate re-running in the same shell."""
        # The second source must stay last: its status is the process status.
        result = run_sourced_zsh('source "$1"; source "$1"', "mysql-work-startup-test")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))


if __name__ == "__main__":
    unittest.main()
