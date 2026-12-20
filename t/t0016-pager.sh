#!/bin/sh

test_description='Test git pagers started for StGit commands

Git starts a pager for commands such as `stg show` when output is to a
terminal. Some pagers, such as util-linux more, read keystrokes from stderr,
so the pager must inherit a terminal for stderr, as it does with git alone.'

. ./test-lib.sh
. "$TEST_DIRECTORY"/lib-terminal.sh

# The pager records whether its stderr is a terminal.
test_expect_success 'Setup' '
    write_script pager <<-\EOF &&
	if test -t 2
	then
	    echo terminal
	else
	    echo not-terminal
	fi >>pager-stderr
	cat >/dev/null
	EOF
    test_commit_bulk --message="base %s" 1 &&
    stg new -m "patch-1" p1 &&
    echo "line 1" >>file.txt &&
    stg add file.txt &&
    stg refresh &&
    echo "line 2" >>file.txt
'

test_expect_success TTY 'Pager stderr is a terminal' '
    rm -f pager-stderr &&
    GIT_PAGER=./pager test_terminal stg show &&
    GIT_PAGER=./pager test_terminal stg log &&
    GIT_PAGER=./pager test_terminal stg diff &&
    test_write_lines terminal terminal terminal >expected &&
    test_cmp expected pager-stderr
'

# Git prints its own error message, as it would without StGit, whether or not
# output is to a terminal.
test_expect_success 'Git error is reported without a terminal' '
    command_error stg show -O --bogus 2>err &&
    cat >expected <<-\EOF &&
	fatal: unrecognized argument: --bogus
	error: `git show` failed
	EOF
    test_cmp expected err
'

test_expect_success TTY 'Git error is reported with a terminal' '
    GIT_PAGER=./pager test_expect_code 2 \
        test_terminal stg --color=never show -O --bogus 2>err &&
    cat >expected <<-\EOF &&
	fatal: unrecognized argument: --bogus
	error: `git show` failed
	EOF
    test_cmp expected err
'

test_done
