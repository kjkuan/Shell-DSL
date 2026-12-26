use v6.d;
use Test;
use Shell::DSL;

# Resolved, since `pwd` prints the physical path (on macOS, $*TMPDIR is under a symlink).
my $tmp = $*TMPDIR.resolve.add("shell-dsl-test-$*PID-{(^10**9).pick}");
$tmp.mkdir;
LEAVE { run 'rm', '-rf', ~$tmp if $tmp.e }

shell :dir($tmp), {
    subtest 'commands', {
        is .pwd, ~$tmp, ':dir sets the initial directory';

        my $log = $tmp.add('runs.txt');
        .bash(«-c "echo ran >> '$log'"»).run;
        is $log.lines.elems, 1, 'a sunk .run runs the command only once';

        is .echo('a')<b c>, 'a b c', '<...> appends to the arguments';
        is .printf('%s-%s', 'x', 'y'), 'x-y', 'arguments are passed as is';

        is .sort(:LC_ALL<C>) <| $log, 'ran', 'common names like sort are commands';
        is (.printf("b\na\n") |> .sort |> .head('-1')), 'a', '... and so are head, etc.';

        my $cmd = .false;
        nok $cmd, 'a failed command is False';
        is $cmd.rc, 1, '... and has its exit code';
        throws-like { .false.sink }, CommandError, 'sinking a failed command throws';
    }

    subtest 'starting programs', {
        my $*ERR = open('/dev/null', :w);  # Silence the "command not found" notes.
        LEAVE $*ERR.close;

        is .no-such-command-xyz.Numeric, 127, 'a missing command exits with 127';
        # (Not `echo`: it may get SIGPIPE, since the missing command never reads.)
        my $p = .true |> .no-such-command-xyz;
        my $ = $p.run;
        is $p.parts».rc, (0, 127), '... also in a pipeline';
        is .ls(:PATH</no/such/dir>).Numeric, 127, "commands are looked up in the command's PATH";

        $tmp.add('hello.sh').spurt: "#!/bin/sh\necho hello\n";
        $tmp.add('hello.sh').chmod: 0o755;
        is ."./hello.sh"(), 'hello', 'a relative program path is relative to the current dir';
        $tmp.add('plain.txt').spurt: "not a program\n";
        is ."./plain.txt"().Numeric, 126, 'a non-executable file exits with 126';
    }

    subtest 'directories and environment', {
        .mkdir('sub');
        .cd('sub');
        is .pwd, ~$tmp.add('sub'), 'a relative .cd is relative to the current dir';
        .cd('..');
        is .pwd, ~$tmp, '.cd .. goes back up';
        nok .cd('no-such-dir'), '.cd to a missing dir fails';

        .export(:SHELL_DSL_TEST<exported>);
        is .bash(«-c 'echo $SHELL_DSL_TEST'»), 'exported', '.export sets env vars for commands';
        nok %*ENV<SHELL_DSL_TEST>:exists, '... without touching %*ENV';
        is .bash(«-c 'echo $SHELL_DSL_TEST'», :SHELL_DSL_TEST<named>), 'named',
            'named args set env vars for one command';
    }

    subtest 'redirections', {
        my $out = $tmp.add('out.txt');
        .bash(«-c 'echo out; echo err >&2'», (:w2</dev/null>)) |> $out;
        is $out.slurp, "out\n", '|> to a file keeps the other redirections';
        .bash(«-c 'echo more; echo err >&2'», (:w2</dev/null>)) |>> $out;
        is $out.slurp, "out\nmore\n", '|>> appends, and keeps the other redirections';
        .echo('io', (:w($out)));
        is $out.slurp, "io\n", 'an IO::Path can be used as a redirection target';
        is (.cat <| $out |> .tr<a-z A-Z>), 'IO', '<| redirects stdin from a file';
        dies-ok { .echo('x', (:bogus<y>)).run }, 'invalid redirection specs are rejected';
    }

    subtest 'pipelines', {
        is ((.echo('abc') |> .cat) |> .tr<a-z A-Z>), 'ABC', '(a |> b) |> c works';

        my $p = .echo('hello') |> .grep('nope') |> .cat;
        throws-like { $p.capture }, CommandError, 'capturing a failed pipeline throws';
        is $p.parts».rc, (0, 1, 0), 'exit codes of each part are available';
        is (.echo('hello') |> .grep('nope') |> .cat).capture(:!check), '', '... unless :!check';

        shell :!pipefail, {
            ok (.echo('hello') |> .grep('nope') |> .cat), ':!pipefail only looks at the last part';
        }
    }

    subtest 'pipe blocks', {
        is (.printf("a\nb\nc\n") |> pb({ .put for .lines.reverse })), "c\nb\na",
            'a block can be captured as the last part';

        is (pb({ .put for <x y z> }) |> pb({ put .lines.join('+') })).capture, 'x+y+z',
            'a block can pipe to another block';

        is (pb(:bin, { $*OUT.write: Blob.new(104, 105) }) |> .cat), 'hi', 'pb(:bin) writes binary';
        is (.printf('abc') |> pb(:bin, { $*OUT.write: Buf.new(.read.list.reverse) })), 'cba',
            'pb(:bin) reads binary';

        my $block = pb({ .lines.elems });
        (.printf("1\n2\n3\n") |> $block).run;
        is $block.result, 3, '.result is the value returned by the block';

        my $file = $tmp.add('from-block.txt');
        pb({ .put for 1..3 }) |> $file;
        is $file.lines, <1 2 3>, 'a block can write to a file';
        is pb({ .lines.sum.put }) <| $file |> .cat, '6', 'a block can read from a file';

        throws-like { .echo('x') |> pb({ die 'oops' }) |> .cat }, X::AdHoc, message => 'oops',
            'an exception thrown in a block is rethrown';
    }

    subtest 'broken pipes', {
        # Like `yes | head -2`: the block is stopped when nobody reads anymore.
        my $p = pb({ .put for 1..* }) |> .head('-2');
        shell :!pipefail, {
            is $p.capture, "1\n2", 'a block writing to a closed pipe stops';
        }
        is $p.parts[0].rc, 141, '... with the exit status of a SIGPIPE';
        throws-like { (pb({ .put for 1..* }) |> .head('-2', (:w</dev/null>))).sink }, CommandError,
            '... which fails the pipeline with :pipefail';
    }

    subtest 'concurrency', {
        # Pipelines started on other threads must not inherit each other's pipes,
        # or they can wait on each other forever.
        my $sh = $_;
        my @results;
        my $all = start {
            for ^5 {
                @results.push: await (1..8).map: -> $i {
                    start { ($sh.seq($i) |> pb({ .put for .lines }) |> $sh.cat |> $sh.wc('-l')).capture.Int }
                }
            }
        }
        await Promise.anyof($all, Promise.in(60));
        ok $all.status ~~ Kept, 'pipelines run in parallel threads all finish'
            or diag $all.status ~~ Broken ?? $all.cause !! 'timed out';
        is-deeply @results, [(1..8).List xx 5], '... with the right output';
    }
}

done-testing;

# vim: syntax=raku ft=raku
