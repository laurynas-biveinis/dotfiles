#!/bin/zsh
#
# The presets below are global Zsh arrays. Subshells inherit them, but Zsh
# omits them from the environment of executed programs. Pass their elements as
# arguments, e.g. cmake .. "${MY8037D[@]}".
#
# CMake options:
# MYxyz, MYxyzD: Oracle MySQL release & debug builds for selected x.y.z
#   versions; some versions have MYxyzD only
# MYxyzB: Oracle MySQL release build for benchmarking (no unit tests or
#   maintainer mode), only for some versions
# PS80xyD: Percona Server 8.0 debug build for selected versions
# MARIA108, MARIA108D: MariaDB 10.8 release and debug build
# FB80xy, FB80xyD: MySQL 8.0 Facebook Patch release and debug builds for
#   selected versions
#
# Extra CMake options:
# MYCLANG, MYCLANGnn: set compiler to clang for CMake, optionally LLVM nn
# MYGCCnn: set compiler to GCC nn for CMake
# MYSAN: add maximum supported Sanitizer configuration
# MY8030_MAX_CORE_DUMP_FLAGS: for 8.0.30 and later, developer entitlements
#   that enable core dumps on macOS Apple Silicon; empty elsewhere
#
# mysql-test-run options:
# MTR_EMD: MTR options to preload libeatmydata
#
# Exported build defaults:
# MY_BUILD_DIR_PREFIX (_build-) identifies build directories by name
# MY_DEFAULT_BUILD_TYPE (debug) is mysql_build's default at the source root
#
# User shell functions:
# - mtr: in a build directory's mysql-test, call mtr with libeatmydata and
#   a fresh tmpdir. On macOS, ASAN_OPTIONS can override the default
#   detect_odr_violation=0
# - rmtr: in a build directory's mysql-test, rebuild and then call mtr
# - rm_tmp_mtr: kill -9 all mysql_server_mock and mysqlrouter processes, then
#   delete all /tmp/mtr-* tmpdirs and the router, mysqld and unique-ID
#   leftovers in /tmp, including those of concurrent runs, and the default X
#   Protocol socket /tmp/mysqlx.sock and its lock file, live or not
# - rm_cores_tmp_mtr: rm_tmp_mtr, plus delete all core files in /cores
# - cmtr, crmtr (also rcmtr): rm_cores_tmp_mtr, then mtr / rmtr
# - lldb_mysqld_core: macOS, open the only core in /cores in lldb against
#   mysqld; run from a build directory's mysql-test
# - mysql_cmake: in a build directory, figure out CMake options & run it. Any
#   arguments will be passed through to CMake. For MySQL before 8.3.0,
#   downloads Boost to ~/vilniusdb/mysql-boost if missing
# - mysql_build [type]: configure and build. From the source root, it enters
#   _build-<type>, creating it if needed, and stays there. In a build
#   directory, it builds there and rejects a type argument. See
#   mysql-work/README.md for naming rules. It updates Git submodules, calls
#   mysql_cmake without arguments, points the source root's
#   compile_commands.json symlink at this build and calls mysql_rebuild
# - mysql_build_all: build all build dirs below
# - mysql_rebuild: run Ninja in a build directory. On macOS, leaves Homebrew's
#   googletest unlinked and, for MySQL before 8.0.33, temporarily unlinks
#   OpenSSL kegs newer than 1.1. An interruption can leave those kegs unlinked
#   until the next such build
# - mysql_rebuild_all: rebuild all build dirs below
#
# Works on Linux and macOS (both Intel and Apple Silicon), with Xcode Command
# Line Tools 27.3 on Apple Silicon.

# mysql-work functions
autoload mysql_find_version_file
autoload mysql_get_version
autoload mysql_need_openssl_unlink_workaround
autoload mysql_lock_openssl_workaround
autoload mysql_maybe_unlink_openssl
autoload mysql_relink_openssl
autoload mysql_unlink_googletest

mysql_export_build_defaults() {
	export MY_DEFAULT_BUILD_TYPE="debug"
	export MY_BUILD_DIR_PREFIX="_build-"
}

mysql_validate_version() {
	declare -r version="$1"
	if ! [[ $version == <0-999>.<0-999>.<0-999> ]]; then
		>&2 echo "Invalid version $version." \
			"Expected format X.Y.Z, each part below 1000"
		return 1
	fi
	return 0
}

mysql_validate_compiler_flag_type() {
	declare -r type="$1"
	if ! [[ $type == (c|cxx|cxx_debug|cxx_release) ]]; then
		>&2 echo \
			"Invalid flag type $type. Can be one of c, cxx, cxx_debug, cxx_release"
		return 1
	fi
	return 0
}

# Sets REPLY to X.Y.Z as an integer that orders like is-at-least, so that
# version comparisons are plain arithmetic. Needs each part below 1000, which
# mysql_validate_version enforces.
mysql_version_number() {
	declare -r -a parts=("${(@s:.:)1}")
	REPLY=$((parts[1] * 1000000 + parts[2] * 1000 + parts[3]))
}

# Validates the start $2, end $3 and type $4 of a flag registration, the type
# with validator function $1, and sets REPLY to its "start-end:type" key with
# start and end as mysql_version_number integers.
mysql_flag_key() {
	declare -r type_validator="$1"
	shift
	if ! mysql_validate_version "$1" || ! mysql_validate_version "$2"; then
		return 1
	fi
	mysql_version_number "$1"
	declare -r -i start_number=$REPLY
	mysql_version_number "$2"
	declare -r -i end_number=$REPLY
	if ((start_number > end_number)); then
		>&2 echo "Start $1 cannot be higher than end $2"
		return 1
	fi
	if ! "$type_validator" "$3"; then
		return 1
	fi
	REPLY="${start_number}-${end_number}:$3"
}

# Registers compiler flags for the inclusive version range [start, end].
# Invalid versions, inverted ranges and invalid types fail without registering.
# A range must cover only versions that need its flags. Merge two ranges into
# one only when every supported version between them needs the flags too, as
# a build or the triggering source code shows; otherwise keep them separate.
# Registering the same range and type again replaces the flags and warns on
# stderr if the previous flags were nonempty.
mysql_add_comp_flags() {
	declare REPLY
	if ! mysql_flag_key mysql_validate_compiler_flag_type "$@"; then
		return 1
	fi
	declare -r key=$REPLY
	if [[ -n "${comp_flags[$key]:-}" ]]; then
		>&2 echo "Attempt to overwrite flags for $1-$2:$3"
	fi
	shift 3
	comp_flags[$key]="$*"
	return 0
}

# Sets reply to the flags among the $3... key/value pairs whose range covers
# version $1 and whose type covers type $2.
mysql_select_flags() {
	declare REPLY
	mysql_version_number "$1"
	declare -r -i version_number=$REPLY
	declare -r type="$2"
	shift 2
	reply=()
	declare range flags range_flag_type
	for range flags in "$@"; do
		range_flag_type=${range##*:}
		# A flag type also covers its underscore-suffixed variants.
		if ((${range%%-*} <= version_number &&
			version_number <= ${${range#*-}%%:*})) &&
				{ [[ "$type" == "$range_flag_type" ]] ||
					[[ "$type" == "$range_flag_type"_* ]]; }; then
			reply+=("$flags")
		fi
	done
}

# Validates version $2 and, with validator function $1, type $3, then sets
# caller-local REPLY to the flags among the $4... key/value pairs selected for
# them, or to empty on failure.
mysql_get_flags() {
	REPLY=
	if ! mysql_validate_version "$2" || ! "$1" "$3"; then
		return 1
	fi
	shift
	declare -a reply
	mysql_select_flags "$@"
	REPLY="${(j: :)reply}"
}

mysql_get_comp_flags() {
	mysql_get_flags mysql_validate_compiler_flag_type "$1" "$2" \
		"${(@kv)comp_flags}"
}

mysql_validate_cmake_flag_type() {
	declare -r type="$1"
	if ! [[ $type == (any|any_debug|any_release) ]]; then
		>&2 echo \
			"Invalid flag type $type. Can be one of any, any_debug, any_release"
		return 1
	fi
	return 0
}

# Registers CMake flags for the inclusive version range [start, end], under
# the failure and range rules above mysql_add_comp_flags.
# Registering the same range and type again appends to the existing flags.
mysql_add_cmake_flags() {
	declare REPLY
	if ! mysql_flag_key mysql_validate_cmake_flag_type "$@"; then
		return 1
	fi
	declare -r key=$REPLY
	if [[ ! -v cmake_flags[$key] ]]; then
		cmake_flags[$key]=""
	fi
	shift 3
	cmake_flags[$key]+=" $*"
	return 0
}

mysql_get_cmake_flags() {
	mysql_get_flags mysql_validate_cmake_flag_type "$1" "$2" \
		"${(@kv)cmake_flags}"
}

# Sets the global array named by $1 to the remaining arguments. The name is
# computed, and NAME=(...) array assignment needs a literal name. The typeset
# precedes set -A because startup's warn_create_global would flag set -A
# creating a global.
mysql_export_array() {
	typeset -ga "$1"
	set -A "$1" "${@[2,-1]}"
}

# Sets MY<version digits>[D|B] for each requested build type using the caller's
# myd (debug), myr (release) or myb (benchmark) array.
mysql_export_version() {
	declare -r version=$1
	shift
	declare REPLY flag_type cmake_var build_type name
	declare -a compiler_args=()
	for flag_type cmake_var in c C_FLAGS cxx CXX_FLAGS \
		cxx_debug CXX_FLAGS_DEBUG cxx_release CXX_FLAGS_RELEASE; do
		mysql_get_comp_flags "$version" "$flag_type"
		compiler_args+=("-DCMAKE_$cmake_var=$REPLY")
	done
	declare -a cmake_args
	for build_type in "$@"; do
		name=MY${version//./}
		case $build_type in
		debug)
			name+=D
			flag_type=any_debug
			cmake_args=("${myd[@]}")
			;;
		release)
			flag_type=any_release
			cmake_args=("${myr[@]}")
			;;
		benchmark)
			name+=B
			flag_type=any_release
			cmake_args=("${myb[@]}")
			;;
		*)
			>&2 echo "Invalid build type $build_type." \
				"Can be one of debug, release, benchmark"
			continue
			;;
		esac
		mysql_get_cmake_flags "$version" "$flag_type"
		cmake_args+=(${=REPLY})
		mysql_export_array "$name" "${cmake_args[@]}" "${compiler_args[@]}"
	done
}

# Ignores the exit status of its mysql_add_*_flags registrations, as
# mysql_export_version does for its mysql_get_*_flags lookups: bad literals are
# already reported on stderr at every shell start, and returning early would
# leave all later presets unset.
mysql_export_environment_helpers() {
	declare -gA comp_flags=()
	declare -gA cmake_flags=()

	declare -r min_version="8.0.18"
	declare -r max_version="26.10.0"
	# The newest versions with compiler presets, which the loops below
	# generate on both platforms.
	declare -ri newest_llvm=21 newest_gcc=14
	declare -i v

	# Platform-specific stuff, both building blocks and complete user
	# variables
	if [[ $OSTYPE == darwin* ]]; then
		if ((! $+commands[brew])); then
			>&2 echo "brew not found on PATH"
			return 1
		fi
		declare -r brew=${commands[brew]:h:h}
		declare -r brew_opt="$brew/opt"
		if [[ $CPUTYPE == arm64 ]]; then
			# Workaround https://bugs.mysql.com/bug.php?id=113047
			# (MTR test main.derived_limit fails with small cost
			# differences) and
			# https://bugs.mysql.com/bug.php?id=113048 (MTR test
			# gis.gis_bugs_crashes fails with a result difference)
			mysql_add_comp_flags "8.1.0" "8.2.0" "cxx" "-ffp-contract=off"
			mysql_add_comp_flags "8.0.18" "8.0.35" "cxx" "-ffp-contract=off"
			# Workaround
			# https://perconadev.atlassian.net/browse/PS-9034
			# (MyRocks configuration failure on Linux virtualized on
			# M1 Mac)
			declare -a fb_common=("-DROCKSDB_BUILD_ARCH=armv8.1-a+crypto")
			declare -ga MY8030_MAX_CORE_DUMP_FLAGS=(
				"-DWITH_DEVELOPER_ENTITLEMENTS=ON")
		else
			declare -a fb_common=()
			declare -ga MY8030_MAX_CORE_DUMP_FLAGS=()
		fi
		declare -a cmake_release=()
		# Homebrew's openssl is OpenSSL 4, which ssl.cmake rejects
		# before 26.10.0. Through 8.0.28 ssl.cmake hints an unversioned
		# keg on either CPU, so pin openssl@1.1 (below). 8.0.29-8.1.0
		# hint openssl@1.1, but homebrew-core no longer ships it, so
		# from 8.0.33 pin openssl@3 through WITH_SSL rather than
		# OPENSSL_ROOT_DIR: a path there is ssl.cmake's custom mode,
		# which copies the dylibs and the openssl CLI into the build
		# tree once as MTR's my_openssl. Without it MTR runs a
		# hard-coded openssl@1.1 CLI up to 8.1.0 and Homebrew's OpenSSL
		# 4 one after.
		mysql_add_cmake_flags "8.0.33" "26.7.0" "any" \
			"-DWITH_SSL=$brew_opt/openssl@3"
		# CMake rejects system FIDO with that non-system SSL once the
		# FIDO server plugin (WebAuthn from 8.2.0) or client plugins are
		# on. 9.7.4 turns WebAuthn on by default, and Percona's default
		# LDAP plugin turns client plugins on. Homebrew's libfido2 links
		# OpenSSL 4 anyway.
		mysql_add_cmake_flags "9.7.4" "9.7.4" "any" "-DWITH_FIDO=bundled"
		declare -a ps_common=("-DWITH_FIDO=bundled")
		# https://bugs.mysql.com/bug.php?id=117299
		# scheduler_perf_dependencies-t.cc @param
		mysql_add_comp_flags "26.7.0" "26.10.0" "cxx" "-Wno-documentation"
		# Bug 119246's -Wnonnull fires only once NDEBUG compiles out the
		# assert(false) before return nullptr, so suppress it in release
		# builds.
		# https://bugs.mysql.com/bug.php?id=119246
		mysql_add_comp_flags "8.0.32" "9.6.0" "cxx_release" "-Wno-nonnull"
		mysql_add_comp_flags "9.0.0" "9.0.1" "cxx" "-Wno-unused-lambda-capture"
		# These presets used to suppress unknown warnings in C++ probes.
		# With a cached positive result for -Wmissing-profile, libmysql
		# still passes -Wno-missing-profile to the C file api_test.c.
		# https://bugs.mysql.com/bug.php?id=120650
		mysql_add_comp_flags "8.0.46" "8.4.13" "c" "-Wno-unknown-warning-option"
		# https://bugs.mysql.com/bug.php?id=120653
		mysql_add_comp_flags "8.0.46" "8.4.13" "cxx" "-Wno-format" \
			"-Wno-missing-format-attribute"
		# Every version before 9.5.0 has the -Wuninitialized-const-pointer
		# and -Wunnecessary-virtual-specifier code behind bugs 119239 and
		# 119242; 9.5.0 fixed both. LLVM 20 and older lack these warnings.
		# LLVM 23 warns about the write-only yynerrs in pars0grm.cc, and
		# LLVM 12 lacks that suppression. Versions before 8.0.32 are not
		# kept buildable with Clang 21.
		# Keep -Wno-unknown-warning-option, which these suppressions need on
		# older LLVM, out of CMake's C++ probes, or the probes accept
		# -Wmissing-profile and libmysql passes -Wno-missing-profile to the
		# C file api_test.c, which -Werror rejects without the C workaround
		# above. Register any option that needs this flag in the loop too,
		# never as cxx: CMAKE_CXX_FLAGS would carry it into the probes
		# without the flag, and its unknown warning option fails every
		# probe.
		# https://bugs.mysql.com/bug.php?id=119239
		# https://bugs.mysql.com/bug.php?id=119242
		declare flag_type
		for flag_type in cxx_debug cxx_release; do
			mysql_add_comp_flags "8.0.32" "9.4.0" "$flag_type" \
				"-Wno-uninitialized-const-pointer" "-Wno-unnecessary-virtual-specifier" \
				"-Wno-unused-but-set-variable" "-Wno-unknown-warning-option"
			# LLVM 12 lacks the option.
			mysql_add_comp_flags "8.0.32" "8.0.34" "$flag_type" \
				"-Wno-deprecated-copy-with-dtor"
			# https://bugs.mysql.com/bug.php?id=119238
			# LLVM 19 and older lack the option.
			mysql_add_comp_flags "8.0.44" "8.0.46" "$flag_type" \
				"-Wno-invalid-specialization"
		done
		# LLVM 23: pars0grm.cc yynerrs
		mysql_add_comp_flags "9.5.0" "26.10.0" "cxx" "-Wno-unused-but-set-variable"
		# https://bugs.mysql.com/bug.php?id=119242
		# 8.x: pkt in native_password_auth_client_nonblocking, removed in 9.0.0.
		# 9.1.0-9.4.0: from_field in find_order_in_list. 9.0.x has neither.
		mysql_add_comp_flags "8.0.32" "8.4.13" "cxx" "-Wno-conditional-uninitialized"
		mysql_add_comp_flags "9.1.0" "9.4.0" "cxx" "-Wno-conditional-uninitialized"
		# https://bugs.mysql.com/bug.php?id=121385
		mysql_add_comp_flags "8.0.43" "8.0.46" "cxx" "-Wno-unused-result"
		mysql_add_comp_flags "8.4.6" "8.4.13" "cxx" "-Wno-unused-result"
		mysql_add_comp_flags "9.4.0" "26.10.0" "cxx" "-Wno-unused-result"
		mysql_add_cmake_flags "8.0.18" "8.0.18" "any" \
			"-DWITH_ZSTD=bundled" "-DWITH_PROTOBUF=bundled"
		mysql_add_cmake_flags "8.0.18" "8.0.28" "any" \
			"-DWITH_SSL=$brew_opt/openssl@1.1" \
			"-DWITH_ICU=$brew_opt/icu4c"
		declare -a -r cxx_old_source_clang_warnings=(
			"-Wno-shadow-field" "-Wno-unqualified-std-cast-call"
			"-Wno-deprecated-copy-with-dtor" "-Wno-bitwise-instead-of-logical"
			"-Wno-unused-label"
			# LLVM 14:
			"-Wno-error=unused-variable" "-Wno-error=missing-noreturn"
			"-Wno-error=extra-semi"
			# LLVM 14 RocksDB:
			"-Wno-error=invalid-offsetof"
			"-Wno-error=conditional-uninitialized"
			# LLVM 17:
			"-Wno-error=implicit-const-int-float-conversion"
		)
		mysql_add_comp_flags "8.0.18" "8.0.28" cxx \
			"${cxx_old_source_clang_warnings[@]}"
		mysql_add_comp_flags "8.0.31" "8.0.31" cxx "-Wno-deprecated-declarations"
		mysql_add_comp_flags "8.0.36" "8.0.36" cxx "-Wno-unused-variable"

		declare -a maria_common=(
			"-DCMAKE_C_FLAGS=-isystem $brew/include"
			"-DCMAKE_CXX_FLAGS=-isystem $brew/include")

		# Currently vectordb is only built on macOS. Only recognized
		# starting from 8.0.32, make it version-dependent if that
		# becomes a problem, in which case adjust the platform-specific
		# fb_common values
		fb_common+=("-DWITH_FB_VECTORDB=ON"
			"-DWITH_OPENMP=$brew_opt/libomp"
			"-DWITH_OPENBLAS=$brew_opt/openblas")

		declare -ga MYCLANG12=("-DCMAKE_C_COMPILER=$brew_opt/llvm@12/bin/clang"
			"-DCMAKE_CXX_COMPILER=$brew_opt/llvm@12/bin/clang++")
		declare -ga MYCLANG13=("-DCMAKE_C_COMPILER=$brew_opt/llvm@13/bin/clang"
			"-DCMAKE_CXX_COMPILER=$brew_opt/llvm@13/bin/clang++")
		# The CMAKE_AR workaround below addresses
		# https://bugs.mysql.com/bug.php?id=113113 (Build failure with
		# Homebrew LLVM 14-19 on macOS). MySQL picks a Homebrew
		# Clang's own ar only since 8.4.4 and 9.2.0. Remove the
		# workaround when those are the oldest supported versions.
		for ((v = 14; v <= newest_llvm; ++v)); do
			mysql_export_array "MYCLANG$v" \
				"-DCMAKE_C_COMPILER=$brew_opt/llvm@$v/bin/clang" \
				"-DCMAKE_CXX_COMPILER=$brew_opt/llvm@$v/bin/clang++" \
				"-DCMAKE_AR=$brew_opt/llvm@$v/bin/llvm-ar"
		done
		declare -ga MYCLANG=("-DCMAKE_C_COMPILER=$brew_opt/llvm/bin/clang"
			"-DCMAKE_CXX_COMPILER=$brew_opt/llvm/bin/clang++"
			"-DCMAKE_AR=$brew_opt/llvm/bin/llvm-ar")
		declare -r gcc_prefix="$brew/bin/"

		declare -r emd_libdir="$brew_opt/libeatmydata/lib/"
		declare -ga MTR_EMD=(
			"--mysqld-env=DYLD_LIBRARY_PATH=$emd_libdir"
			"--mysqld-env=DYLD_FORCE_FLAT_NAMESPACE=1"
			"--mysqld-env=DYLD_INSERT_LIBRARIES=$emd_libdir/libeatmydata.dylib")
	else
		# Linux-only because of https://bugs.mysql.com/bug.php?id=115471
		declare -a cmake_release=("-DWITH_LTO=ON")
		# FIXME(laurynas): convert all warning -Wno- to -Wno-error=
		mysql_add_comp_flags "8.0.18" "8.0.28" cxx "-Wno-unused-label"
		# FIXME(laurynas): fix in fb-mysql?
		mysql_add_comp_flags "8.0.18" "8.0.35" cxx \
			"-Wno-error=ignored-attributes"
		declare -a maria_common=()
		declare -a ps_common=()
		if [[ $CPUTYPE == aarch64 ]]; then
			# Workaround
			# https://perconadev.atlassian.net/browse/PS-9034
			# (MyRocks configuration failure on Linux virtualized on
			# M1 Mac)
			declare -a fb_common=("-DROCKSDB_BUILD_ARCH=armv8.1-a+crypto")
		else
			declare -a fb_common=()
		fi

		declare -ga MY8030_MAX_CORE_DUMP_FLAGS=()
		for ((v = 12; v <= newest_llvm; ++v)); do
			mysql_export_array "MYCLANG$v" "-DCMAKE_C_COMPILER=clang-$v" \
				"-DCMAKE_CXX_COMPILER=clang++-$v"
		done
		declare -ga MYCLANG=("-DCMAKE_C_COMPILER=clang"
			"-DCMAKE_CXX_COMPILER=clang++")
		declare -r gcc_prefix=

		# FIXME(laurynas): incorrect for aarch64
		declare -ga MTR_EMD=(
			"--mysqld-env=LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libeatmydata.so")
	fi

	# Platform-independent helpers

	for ((v = 11; v <= newest_gcc; ++v)); do
		mysql_export_array "MYGCC$v" "-DCMAKE_C_COMPILER=${gcc_prefix}gcc-$v" \
			"-DCMAKE_CXX_COMPILER=${gcc_prefix}g++-$v"
	done
	declare -ga MYSAN=("-DWITH_ASAN=ON" "-DWITH_ASAN_SCOPE=ON" "-DWITH_UBSAN=ON")

	# Common building blocks

	mysql_add_comp_flags "${min_version}" "${max_version}" "cxx" "-g"
	mysql_add_comp_flags "${min_version}" "${max_version}" "cxx_release" \
		"-O2" "-DNDEBUG"

	declare -a -r cmake_common=("-DCMAKE_EXPORT_COMPILE_COMMANDS=ON"
		"-DFORCE_UNSUPPORTED_COMPILER=ON")
	cmake_release+=("${cmake_common[@]}" "-DBUILD_CONFIG=mysql_release"
		"-DCMAKE_BUILD_TYPE=Release")
	declare -a -r cmake_debug=("${cmake_common[@]}" "-DCMAKE_BUILD_TYPE=Debug"
		"-DWITH_DEBUG=ON" "-DMYSQL_MAINTAINER_MODE=ON")

	declare -a -r my=("-DWITH_SYSTEM_LIBS=ON"
		"-DWITH_NDBCLUSTER_STORAGE_ENGINE=OFF")
	declare -a -r myd=("${cmake_debug[@]}" "${my[@]}")
	declare -a -r myr=("${cmake_release[@]}" "${my[@]}"
		"-DMYSQL_MAINTAINER_MODE=ON")
	declare -a -r myb=("${cmake_release[@]}" "${my[@]}" "-DWITH_UNIT_TESTS=OFF")

	# Workaround Facebook tooling incompatibility with git worktrees
	fb_common+=("-DMYSQL_GITHASH=0" "-DMYSQL_GITDATE=2100-02-29"
		"-DROCKSDB_GITHASH=0" "-DROCKSDB_GITDATE=2100-02-29")

	maria_common+=("-DPLUGIN_MROONGA=NO" "-DPLUGIN_CONNECT=NO")

	# Version-specific building blocks, descending order

	mysql_add_cmake_flags "8.0.33" "${max_version}" any \
		"-DFORCE_COLORED_OUTPUT=ON"

	# LLVM 23 rejects @tparam Type in variable_length_integers.h throughout
	# this range. https://bugs.mysql.com/bug.php?id=117299 also covers
	# filesystem.h's missing @throws description (8.3.0-9.1.0) and
	# ddl0bulk.h's stale @param prebuilt (9.2.0).
	mysql_add_comp_flags "8.3.0" "9.6.0" cxx "-Wno-documentation"

	mysql_add_comp_flags "9.1.0" "9.1.0" cxx "-Wno-unused-const-variable"

	mysql_add_comp_flags "8.4.3" "8.4.3" cxx "-Wno-unused-const-variable"

	mysql_add_cmake_flags "8.0.18" "8.2.0" any \
		"-DDOWNLOAD_BOOST=ON" \
		"-DWITH_BOOST=~/vilniusdb/mysql-boost/"

	mysql_add_cmake_flags "8.0.32" "8.0.36" any "-DWITH_UNIT_TESTS=OFF"

	mysql_add_cmake_flags "8.0.33" "8.0.33" any "-DWITH_RAPIDJSON=bundled"

	mysql_add_comp_flags "8.0.28" "8.0.29" cxx_debug \
		"-Wno-deprecated-declarations"

	mysql_add_cmake_flags "8.0.27" "8.0.28" any "-DWITH_FIDO=bundled"

	mysql_add_comp_flags "8.0.18" "8.0.28" cxx_debug \
		"-Wno-unknown-warning-option" \
		"-Wno-unused-but-set-variable" \
		"-Wno-discarded-qualifiers"

	mysql_add_cmake_flags "8.0.18" "8.0.28" "any" \
		"-DWITH_RAPIDJSON=bundled" "-DWITH_LZ4=bundled"

	declare -a -r fb8028_extra=("-DWITH_UNIT_TESTS=OFF")

	mysql_add_cmake_flags "8.0.26" "8.0.26" any "-DENABLE_DOWNLOADS=ON"
	mysql_add_cmake_flags "8.0.26" "8.0.26" any_debug "-DDEBUG_EXTNAME=OFF"

	mysql_add_comp_flags "8.0.18" "8.0.18" cxx \
		"-Wno-deprecated-declarations" \
		"-Wno-unused-result" \
		"-Wno-range-loop-construct" \
		"-Wno-non-c-typedef-for-linkage"

	# Paydirt!

	mysql_export_version 26.10.0 debug release
	mysql_export_version 26.7.0 debug release
	mysql_export_version 9.7.4 debug release
	mysql_export_version 9.7.2 debug release
	mysql_export_version 9.7.1 debug release
	mysql_export_version 9.7.0 debug release
	mysql_export_version 9.6.0 debug release
	mysql_export_version 9.5.0 debug release
	mysql_export_version 9.4.0 debug release
	mysql_export_version 9.3.0 debug release
	mysql_export_version 9.2.0 debug release
	mysql_export_version 9.1.0 debug release
	mysql_export_version 9.0.1 debug release
	mysql_export_version 9.0.0 debug release
	mysql_export_version 8.4.13 debug release
	mysql_export_version 8.4.11 debug release
	mysql_export_version 8.4.9 debug release
	mysql_export_version 8.4.8 debug release
	mysql_export_version 8.4.7 debug release
	mysql_export_version 8.4.6 debug release
	mysql_export_version 8.4.5 debug release
	mysql_export_version 8.4.4 debug release
	mysql_export_version 8.4.3 debug release
	mysql_export_version 8.4.2 debug release
	mysql_export_version 8.4.1 debug release
	mysql_export_version 8.4.0 debug release
	mysql_export_version 8.3.0 debug release
	mysql_export_version 8.2.0 debug release
	mysql_export_version 8.1.0 debug release
	mysql_export_version 8.0.46 debug benchmark release
	mysql_export_version 8.0.45 debug benchmark release
	mysql_export_version 8.0.44 debug release
	mysql_export_version 8.0.43 debug release
	mysql_export_version 8.0.42 debug release
	mysql_export_version 8.0.41 debug release
	mysql_export_version 8.0.40 debug benchmark release
	mysql_export_version 8.0.39 debug release
	mysql_export_version 8.0.38 debug release
	mysql_export_version 8.0.37 debug release
	mysql_export_version 8.0.36 debug release

	declare -ga PS8036D=("${MY8036D[@]}" "${ps_common[@]}")

	declare -ga FB8036D=("${MY8036D[@]}" "${fb_common[@]}")
	declare -ga FB8036=("${MY8036[@]}" "${fb_common[@]}")

	mysql_export_version 8.0.35 debug release

	declare -ga PS8035D=("${MY8035D[@]}" "${ps_common[@]}")

	mysql_export_version 8.0.34 debug release

	declare -ga PS8034D=("${MY8034D[@]}" "${ps_common[@]}")

	mysql_export_version 8.0.33 debug release
	mysql_export_version 8.0.32 debug release

	declare -ga FB8032D=("${MY8032D[@]}" "${fb_common[@]}")
	declare -ga FB8032=("${MY8032[@]}" "${fb_common[@]}")

	mysql_export_version 8.0.31 debug
	mysql_export_version 8.0.30 debug
	mysql_export_version 8.0.29 debug
	mysql_export_version 8.0.28 release debug

	declare -ga FB8028=("${MY8028[@]}" "${fb_common[@]}" "${fb8028_extra[@]}")
	declare -ga FB8028D=("${MY8028D[@]}" "${fb_common[@]}" "${fb8028_extra[@]}")

	mysql_export_version 8.0.27 debug
	mysql_export_version 8.0.26 release debug

	declare -ga FB8026=("${MY8026[@]}" "${fb_common[@]}")
	declare -ga FB8026D=("${MY8026D[@]}" "${fb_common[@]}")

	mysql_export_version 8.0.18 release debug

	declare -ga MARIA108=("${cmake_release[@]}" "${maria_common[@]}")
	declare -ga MARIA108D=("${cmake_debug[@]}" "${maria_common[@]}")
}

mysql_determine_flavor() {
	declare -r version_file="$1"

	if [ -d ./rocksdb ]; then
		echo "facebook"
		return 0
	fi

	declare version_extra_str
	# grep exit status 1 means no match, which is not an error here
	version_extra_str=$(grep MYSQL_VERSION_EXTRA "$version_file") ||
		(($? == 1)) || return 1
	declare -r version_extra_str
	declare -r version_extra="${version_extra_str/MYSQL_VERSION_EXTRA=/}"
	if [[ "$version_extra" =~ ^-[0-9]+$ ]]; then
		echo "percona"
		return 0
	fi

	declare server_maturity
	server_maturity=$(grep SERVER_MATURITY "$version_file") ||
		(($? == 1)) || return 1
	declare -r server_maturity
	if [ -n "$server_maturity" ]; then
		echo "mariadb"
		return 0
	fi

	echo "mysql"
	return 0
}

# Any arguments will be passed through to CMake
mysql_cmake() {
	declare -a release_flags=() debug_flags=() benchmark_flags=()

	pushd .. || return 1

	declare version_file version flavor
	if ! version_file=$(mysql_find_version_file); then
		popd
		return 1
	fi

	if ! version=$(mysql_get_version "$version_file"); then
		popd
		return 1
	fi

	if ! flavor=$(mysql_determine_flavor "$version_file"); then
		popd
		return 1
	fi
	declare -r version_file version flavor

	popd || return 1

	case "$flavor" in
	"mysql")
		echo "Configuring MySQL $version"
		case "$version" in
		26.10.0)
			declare -a release_flags=("${MY26100[@]}")
			declare -a debug_flags=("${MY26100D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		26.7.0)
			declare -a release_flags=("${MY2670[@]}")
			declare -a debug_flags=("${MY2670D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.7.4)
			declare -a release_flags=("${MY974[@]}")
			declare -a debug_flags=("${MY974D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.7.2)
			declare -a release_flags=("${MY972[@]}")
			declare -a debug_flags=("${MY972D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.7.1)
			declare -a release_flags=("${MY971[@]}")
			declare -a debug_flags=("${MY971D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.7.0)
			declare -a release_flags=("${MY970[@]}")
			declare -a debug_flags=("${MY970D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.6.0)
			declare -a release_flags=("${MY960[@]}")
			declare -a debug_flags=("${MY960D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.5.0)
			declare -a release_flags=("${MY950[@]}")
			declare -a debug_flags=("${MY950D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.4.0)
			declare -a release_flags=("${MY940[@]}")
			declare -a debug_flags=("${MY940D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.3.0)
			declare -a release_flags=("${MY930[@]}")
			declare -a debug_flags=("${MY930D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.2.0)
			declare -a release_flags=("${MY920[@]}")
			declare -a debug_flags=("${MY920D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.1.0)
			declare -a release_flags=("${MY910[@]}")
			declare -a debug_flags=("${MY910D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.0.1)
			declare -a release_flags=("${MY901[@]}")
			declare -a debug_flags=("${MY901D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		9.0.0)
			declare -a release_flags=("${MY900[@]}")
			declare -a debug_flags=("${MY900D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.13)
			declare -a release_flags=("${MY8413[@]}")
			declare -a debug_flags=("${MY8413D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.11)
			declare -a release_flags=("${MY8411[@]}")
			declare -a debug_flags=("${MY8411D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.9)
			declare -a release_flags=("${MY849[@]}")
			declare -a debug_flags=("${MY849D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.8)
			declare -a release_flags=("${MY848[@]}")
			declare -a debug_flags=("${MY848D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.7)
			declare -a release_flags=("${MY847[@]}")
			declare -a debug_flags=("${MY847D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.6)
			declare -a release_flags=("${MY846[@]}")
			declare -a debug_flags=("${MY846D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.5)
			declare -a release_flags=("${MY845[@]}")
			declare -a debug_flags=("${MY845D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.4)
			declare -a release_flags=("${MY844[@]}")
			declare -a debug_flags=("${MY844D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.3)
			declare -a release_flags=("${MY843[@]}")
			declare -a debug_flags=("${MY843D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.2)
			declare -a release_flags=("${MY842[@]}")
			declare -a debug_flags=("${MY842D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.1)
			declare -a release_flags=("${MY841[@]}")
			declare -a debug_flags=("${MY841D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.4.0)
			declare -a release_flags=("${MY840[@]}")
			declare -a debug_flags=("${MY840D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.3.0)
			declare -a release_flags=("${MY830[@]}")
			declare -a debug_flags=("${MY830D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.2.0)
			declare -a release_flags=("${MY820[@]}")
			declare -a debug_flags=("${MY820D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.1.0)
			declare -a release_flags=("${MY810[@]}")
			declare -a debug_flags=("${MY810D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.46)
			declare -a release_flags=("${MY8046[@]}")
			declare -a benchmark_flags=("${MY8046B[@]}")
			declare -a debug_flags=("${MY8046D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.45)
			declare -a release_flags=("${MY8045[@]}")
			declare -a benchmark_flags=("${MY8045B[@]}")
			declare -a debug_flags=("${MY8045D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.44)
			declare -a release_flags=("${MY8044[@]}")
			declare -a debug_flags=("${MY8044D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.43)
			declare -a release_flags=("${MY8043[@]}")
			declare -a debug_flags=("${MY8043D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.42)
			declare -a release_flags=("${MY8042[@]}")
			declare -a debug_flags=("${MY8042D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.41)
			declare -a release_flags=("${MY8041[@]}")
			declare -a debug_flags=("${MY8041D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.40)
			declare -a release_flags=("${MY8040[@]}")
			declare -a benchmark_flags=("${MY8040B[@]}")
			declare -a debug_flags=("${MY8040D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.39)
			declare -a release_flags=("${MY8039[@]}")
			declare -a debug_flags=("${MY8039D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.38)
			declare -a release_flags=("${MY8038[@]}")
			declare -a debug_flags=("${MY8038D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.37)
			declare -a release_flags=("${MY8037[@]}")
			declare -a debug_flags=("${MY8037D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.36)
			declare -a release_flags=("${MY8036[@]}")
			declare -a debug_flags=("${MY8036D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.35)
			declare -a release_flags=("${MY8035[@]}")
			declare -a debug_flags=("${MY8035D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.34)
			declare -a release_flags=("${MY8034[@]}")
			declare -a debug_flags=("${MY8034D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.33)
			declare -a release_flags=("${MY8033[@]}")
			declare -a debug_flags=("${MY8033D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.32)
			declare -a release_flags=("${MY8032[@]}")
			declare -a debug_flags=("${MY8032D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.31)
			declare -a debug_flags=("${MY8031D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.30)
			declare -a debug_flags=("${MY8030D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.29)
			declare -a debug_flags=("${MY8029D[@]}")
			declare -a -r core_dump_flags=()
			;;
		8.0.28)
			declare -a release_flags=("${MY8028[@]}")
			declare -a debug_flags=("${MY8028D[@]}")
			declare -a -r core_dump_flags=()
			;;
		8.0.18)
			declare -a release_flags=("${MY8018[@]}")
			declare -a debug_flags=("${MY8018D[@]}")
			declare -a -r core_dump_flags=()
			;;
		*)
			>&2 echo "Unsupported version, please implement"
			return 1
			;;
		esac
		;;
	"facebook")
		echo "Configuring Facebook MySQL $version"
		case "$version" in
		8.0.36)
			declare -a release_flags=("${FB8036[@]}")
			declare -a debug_flags=("${FB8036D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.32)
			declare -a release_flags=("${FB8032[@]}")
			declare -a debug_flags=("${FB8032D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.28)
			declare -a release_flags=("${FB8028[@]}")
			declare -a debug_flags=("${FB8028D[@]}")
			declare -a -r core_dump_flags=()
			;;
		*)
			>&2 echo "Unsupported version, please add"
			return 1
			;;
		esac
		;;
	"percona")
		echo "Configuring Percona Server $version"
		case "$version" in
		8.0.36)
			declare -a debug_flags=("${PS8036D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.35)
			declare -a debug_flags=("${PS8035D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		8.0.34)
			declare -a debug_flags=("${PS8034D[@]}")
			declare -a -r \
				core_dump_flags=("${MY8030_MAX_CORE_DUMP_FLAGS[@]}")
			;;
		*)
			>&2 echo "Unsupported version, please add"
			return 1
			;;
		esac
		;;
	"mariadb")
		>&2 echo "MariaDB unsupported, please add"
		return 1
		;;
	*)
		>&2 echo "Unsupported flavor, should have caught sooner"
		return 1
		;;
	esac

	# build directory can be named arbitrarily as long as it starts with a
	# $MY_BUILD_DIR_PREFIX. The build type is determined by the presence of
	# certain substrings in the name.
	declare -r build_dir="${PWD:t}"
	declare -a build_flags=()

	case "$build_dir" in
	*debug*)
		echo "Debug build"
		declare -r build_type=debug
		build_flags=("${debug_flags[@]}")
		;;
	*release*)
		echo "Release build"
		declare -r build_type=release
		build_flags=("${release_flags[@]}")
		;;
	*benchmark*)
		echo "Release benchmark build"
		declare -r build_type=benchmark
		build_flags=("${benchmark_flags[@]}")
		;;
	*)
		>&2 echo "Must choose one of debug, release, benchmark"
		return 1
		;;
	esac

	if [[ -z ${build_flags[*]} ]]; then
		>&2 echo "$build_type build unsupported for $flavor $version"
		return 1
	fi

	case "$build_dir" in
	*san*)
		echo "Using sanitizers"
		declare -i -r sanitizers=1
		build_flags+=("${MYSAN[@]}")
		;;
	*)
		echo "Not using sanitizers, enabling macOS core dumps if needed"
		declare -i -r sanitizers=0
		build_flags+=("${core_dump_flags[@]}")
		;;
	esac

	case "$build_dir" in
	*valgrind*)
		echo "Using Valgrind"
		if [ "$sanitizers" -eq 1 ]; then
			>&2 echo "Valgrind is incompatible with sanitizers"
			return 1
		fi
		build_flags+=("-DWITH_VALGRIND=ON")
		;;
	esac

	declare preset= compiler= compiler_version=
	case "$build_dir" in
	*llvm-<->*)
		compiler_version="${${(M)build_dir##*llvm-<->}##*llvm-}"
		preset="MYCLANG$compiler_version" compiler="LLVM $compiler_version"
		;;
	*gcc-<->*)
		compiler_version="${${(M)build_dir##*gcc-<->}##*gcc-}"
		preset="MYGCC$compiler_version" compiler="GCC $compiler_version"
		;;
	*llvm*)
		preset=MYCLANG compiler=LLVM
		;;
	*gcc*)
		preset=MYGCC compiler=GCC
		;;
	esac
	if [[ -n $preset ]]; then
		if ((! ${(P)+preset})); then
			>&2 echo "No compiler preset for $compiler"
			return 1
		fi
		echo "Using $compiler"
		build_flags+=("${(@P)preset}")
	fi

	# TODO(laurynas): we might want to brew unlink boost temporarily for
	# configuration and build, but each of these functions may be called
	# independently. Re-linking at the end of configuration just to unlink
	# again at the start of the build would work, but it is not nice.

	echo "CMake options: ${build_flags[@]} $@"
	cmake -G Ninja .. "${build_flags[@]}" "$@"
}

# Incremental rebuild command, should be called from the build directory one
# level below the source tree.
# TODO(laurynas): make it work from two levels below the source tree too (for
# example _build-debug/mysql-test)
mysql_rebuild() (
	pushd .. || return 1
	declare -i workaround_ssl
	if ! workaround_ssl=$(mysql_need_openssl_unlink_workaround); then
		popd
		return 1
	fi
	declare -r workaround_ssl
	popd || return 1

	mysql_unlink_googletest || return 1
	rm -f dev.entitlements
	mysql_lock_openssl_workaround $workaround_ssl || return 1
	declare -i rebuild_status=0
	mysql_maybe_unlink_openssl $workaround_ssl && ninja || rebuild_status=$?
	mysql_relink_openssl $workaround_ssl

	return rebuild_status
)

mysql_build() {
	if [[ ${PWD:t} == "$MY_BUILD_DIR_PREFIX"* && -n ${1-} ]]; then
		>&2 echo "Build type given but already in a build dir"
		return 1
	fi

	# Interrupting this slow step must not leave an empty build directory.
	if git rev-parse --is-inside-work-tree >/dev/null 2>&1; then
		git submodule update --init --recursive || return $?
	fi

	declare new_build_dir=
	if [[ ${PWD:t} != "$MY_BUILD_DIR_PREFIX"* ]]; then
		declare -r build_dir="$MY_BUILD_DIR_PREFIX${1:-$MY_DEFAULT_BUILD_TYPE}"
		if [[ ! -d $build_dir ]]; then
			mkdir -- "$build_dir" || return 1
			new_build_dir=$build_dir
		fi
		cd -- "$build_dir" || return 1
	fi

	mysql_cmake || {
		declare -i -r cmake_status=$?
		declare -a -r entries=(*(DNY1))
		if [[ -n $new_build_dir ]] && ((${#entries[@]} == 0)); then
			cd .. && rmdir -- "$new_build_dir"
		fi
		return "$cmake_status"
	}

	# TODO(laurynas): an option for temp builds that does not touch the
	# symlink
	ln -sf "${PWD:t}/compile_commands.json" ..

	mysql_rebuild
}

# Must be called from the directory containing all the build directories
for_all_build_dirs() {
	local command="$1"
	local build_dir
	for build_dir in "$MY_BUILD_DIR_PREFIX"*; do
		if [ ! -d "$build_dir" ]; then
			continue
		fi

		pushd "$build_dir" || return 1

		$command

		declare -i build_status=$?
		popd || return 1
		if [ $build_status -ne 0 ]; then
			return $build_status
		fi
	done
}

# Must be called from the directory containing all the build directories
mysql_rebuild_all() {
	for_all_build_dirs mysql_rebuild
}

# Must be called from the directory containing all the build directories
mysql_build_all() {
	for_all_build_dirs mysql_build
}

mtr() {
	declare -r mktemp_template="/tmp/mtr-XXXX"
	# The temp directory is left around for both successful and error
	# returns in case a run needs to be reviewed or debugged.
	declare mtr_emd_tmp_dir
	mtr_emd_tmp_dir=$(mktemp -d "$mktemp_template") ||
		{
			>&2 echo "Failed to create a temp dir like $mktemp_template"
			return 1
		}
	declare -r mtr_emd_tmp_dir

	# Disable malloc none zone to get rid of many "malloc: nano zone
	# abandoned due to inability to preallocate reserved vm space" messages
	if [[ $OSTYPE == darwin* ]]; then
		# Disable ASan ODR violation detection until
		# https://bugs.mysql.com/bug.php?id=116372 is fixed
		# Remove this workaround once 8.0.44 / 8.4.7 / 9.5.0 are the
		# oldest supported versions
		# With --sanitize, MTR workers replace ASAN_OPTIONS.
		MallocNanoZone=0 \
			ASAN_OPTIONS="detect_odr_violation=0${ASAN_OPTIONS:+:$ASAN_OPTIONS}" \
			./mtr "${MTR_EMD[@]}" --tmpdir="$mtr_emd_tmp_dir" "$@" || return $?
	else
		./mtr "${MTR_EMD[@]}" --tmpdir="$mtr_emd_tmp_dir" "$@" || return $?
	fi
}

rmtr() {
	pushd .. || return 1
	mysql_rebuild
	declare -i -r build_status=$?
	popd || return 1
	if [ $build_status -ne 0 ]; then
		return $build_status
	fi

	mtr "$@"
}

rm_tmp_mtr() {
	killall -9 mysql_server_mock 2>/dev/null
	killall -9 mysqlrouter 2>/dev/null
	rm -rf /tmp/mtr-*(N) /tmp/router-*(N) /tmp/mysqld-*(N) \
		/tmp/mysql-unique-ids /tmp/mysqlx.sock /tmp/mysqlx.sock.lock
}

rm_cores_tmp_mtr() {
	rm -rf /cores/*(N)
	rm_tmp_mtr
}

cmtr() {
	rm_cores_tmp_mtr
	mtr "$@"
}

crmtr() {
	rm_cores_tmp_mtr
	rmtr "$@"
}

rcmtr() {
	crmtr "$@"
}

# macOS specific
lldb_mysqld_core() {
	declare -a -r cores=(/cores/*(N))
	[[ ${#cores[@]} -ne 1 ]] && {
		>&2 echo "Error: not exactly one core file in /cores"
		return 1
	}
	lldb ../runtime_output_directory/mysqld -c "${cores[1]}"
}

() {
	setopt local_options no_unset warn_create_global
	mysql_export_build_defaults
	mysql_export_environment_helpers
}
