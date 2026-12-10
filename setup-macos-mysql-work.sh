#!/bin/sh

set -eu

# Not actually meant for running as an invoked script, but rather as a sequence
# of steps to consult and copy and paste into the terminal, and to do some
# unscripted steps manually.

# Do setup-macos-python.sh first

# Some MySQL 8.0 versions also need an openssl@1.1 keg at
# $(brew --prefix)/opt/openssl@1.1, which homebrew-core no longer ships.
# mysql-work/README.md lists them.
# TODO(laurynas): document how to install this keg on a new machine.

brew install ghostscript bison libfido2 doxygen graphviz lz4 libeatmydata \
	rapidjson protobuf@21 llvm@14 llvm@15 llvm@16 llvm@17 llvm@18 llvm@19 \
	llvm@20 llvm@21 openblas perl mysql-client@8.0 openssl@3

# Set the default clang-format version to what upstreams use. Note that this
# does not affect clangd.
sudo ln -sf /opt/homebrew/opt/llvm@18/bin/clang-format \
	/usr/local/bin/clang-format
brew link protobuf@21

# Needs to be re-executed after every Xcode or Command Line Tools update
sudo ln -sf /opt/homebrew/opt/gcc/lib/gcc/current/libgfortran.a \
	"$(xcrun --show-sdk-path)/usr/lib/libgfortran.a"

# Perl
# TODO(laurynas): does not survive upgrades, do what the Perl formula advises
# with local::lib
/opt/homebrew/opt/perl/bin/cpan DBI
/opt/homebrew/opt/perl/bin/cpan JSON
/opt/homebrew/opt/perl/bin/cpan Expect
DBD_MYSQL_CONFIG=/opt/homebrew/opt/mysql-client@8.0/bin/mysql_config \
	/opt/homebrew/opt/perl/bin/cpan DBD::mysql

# Python
mkdir ~/vilniusdb
virtualenv ~/vilniusdb/mysql-python-env
# shellcheck disable=SC1090
. ~/vilniusdb/mysql-python-env/bin/activate
# https://github.com/orgs/Homebrew/discussions/5547#discussioncomment-10292879
PKG_CONFIG_PATH=/opt/homebrew/opt/mysql-client@8.0/lib/pkgconfig \
	pip install --force-reinstall --no-cache mysqlclient
pip install mysql-connector-python==8.0.33
