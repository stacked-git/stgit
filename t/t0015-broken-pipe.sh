#!/bin/sh

test_description='Test output to a broken pipe

When whatever reads StGit output exits early, e.g. with `stg series | head`,
StGit exits quietly with status 141, as git does.'

. ./test-lib.sh

test_lazy_prereq PIPE '
    mkfifo fifo
'

if ! test_have_prereq PIPE
then
    skip_all="mkfifo is not available"
    test_done
fi

# Run a command with its stdout connected to a pipe whose reader has already
# exited, and check its exit status. The FIFO makes the command wait until the
# reader is gone, so any write to the pipe fails. The reader is a subshell so
# that closing its stdin cannot affect the test shell.
#
# With --stderr, stderr is connected to the broken pipe as well. Otherwise,
# nothing must be written to stderr.
expect_code_with_broken_pipe () {
    with_stderr= &&
    if test "$1" = "--stderr"
    then
        with_stderr=yes &&
        shift
    fi &&
    want_code=$1 &&
    shift &&
    rm -f fifo rc err &&
    mkfifo fifo &&
    if test -n "$with_stderr"
    then
        { cat fifo >/dev/null; "$@" 2>&1; echo $? >rc; } | ( exec 0<&-; echo >fifo )
    else
        { cat fifo >/dev/null; "$@" 2>err; echo $? >rc; } | ( exec 0<&-; echo >fifo ) &&
        test_must_be_empty err
    fi &&
    echo "$want_code" >expected-rc &&
    test_cmp expected-rc rc
}

broken_pipe () {
    expect_code_with_broken_pipe 141 "$@"
}

test_expect_success 'Setup' '
    test_commit_bulk --message="base %s" 2 &&
    for i in 1 2 3; do
        stg new -m "patch-$i" "p$i" &&
        echo "line $i" >>file.txt &&
        stg add file.txt &&
        stg refresh || return 1
    done
'

test_expect_success 'Version' '
    broken_pipe stg version &&
    broken_pipe stg version --short &&
    broken_pipe stg --version
'

test_expect_success 'Help' '
    broken_pipe stg help &&
    broken_pipe stg --help &&
    broken_pipe stg series --help &&
    broken_pipe stg help series
'

test_expect_success 'Commands writing to stdout' '
    broken_pipe stg series &&
    broken_pipe stg series --count &&
    broken_pipe stg top &&
    broken_pipe stg id &&
    broken_pipe stg branch &&
    broken_pipe stg patches file.txt &&
    broken_pipe stg files p1 &&
    broken_pipe stg show p1 &&
    broken_pipe stg export --stdout &&
    broken_pipe stg edit --save-template=- p1 &&
    broken_pipe stg completion bash
'

test_expect_success 'Commands where git writes to stdout' '
    broken_pipe stg diff -r p1 &&
    broken_pipe stg log
'

test_expect_success 'Interrupted transaction changes nothing' '
    stg series >series-before &&
    broken_pipe stg pop --all &&
    stg series >series-after &&
    test_cmp series-before series-after &&
    git diff --exit-code HEAD
'

test_expect_success 'Interrupted uncommit changes nothing' '
    stg series >series-before &&
    git rev-parse HEAD >head-before &&
    broken_pipe stg uncommit &&
    broken_pipe stg uncommit --to HEAD~4 &&
    stg series >series-after &&
    git rev-parse HEAD >head-after &&
    test_cmp series-before series-after &&
    test_cmp head-before head-after
'

test_expect_success 'Shell alias' '
    test_config stgit.alias.ls-files "!git ls-files" &&
    broken_pipe stg ls-files
'

test_expect_success 'Messages to a broken stderr' '
    expect_code_with_broken_pipe --stderr 2 stg next &&
    expect_code_with_broken_pipe --stderr 1 stg version --bad-option &&
    expect_code_with_broken_pipe --stderr 141 stg series
'

test_expect_success 'Command that writes nothing succeeds' '
    expect_code_with_broken_pipe 0 stg series --hidden
'

test_expect_success 'Shell alias killed by a signal' '
    test_config stgit.alias.die "!kill -TERM \$\$" &&
    test_expect_code 143 stg die
'

# A git wrapper that, when its arguments include $FAIL_EARLY_ARG, exits with an
# error without reading its stdin. All other git commands run normally.
test_expect_success 'Setup git that exits early' '
    real_git=$(command -v git) &&
    mkdir fake-bin &&
    write_script fake-bin/git <<-EOF
	for arg
	do
	    if test "\$arg" = "\$FAIL_EARLY_ARG"
	    then
	        echo "fatal: exited early without reading input" >&2
	        exit 128
	    fi
	done
	exec "$real_git" "\$@"
	EOF
'

# The input to git in these tests is larger than a pipe buffer so that StGit
# is still writing it when git exits. The reported failure must be git's, not
# a broken pipe.
test_expect_success 'Git exits before reading all input from StGit' '
    test_seq 1 40000 >big.txt &&
    git add big.txt &&
    git diff --cached >big.diff &&
    git rm -q --cached big.txt &&
    rm big.txt &&
    test $(wc -c <big.diff) -gt 131072 &&
    PATH="$PWD/fake-bin:$PATH" FAIL_EARLY_ARG=apply \
        command_error stg import big.diff 2>err &&
    grep "exited early without reading input" err &&
    test "$(stg top)" = p3
'

test_expect_success 'Git exits before reading all paths from StGit' '
    mkdir many &&
    for i in $(test_seq 1 2500)
    do
        echo $i >many/path-that-is-long-enough-to-fill-the-pipe-$i.txt || return 1
    done &&
    stg add many &&
    stg refresh &&
    for f in many/*.txt
    do
        echo changed >>"$f" || return 1
    done &&
    PATH="$PWD/fake-bin:$PATH" FAIL_EARLY_ARG=--ignore-skip-worktree-entries \
        command_error stg refresh 2>err &&
    grep "exited early without reading input" err &&
    test -n "$(git diff --name-only)"
'

test_done
