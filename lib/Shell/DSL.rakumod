use v6.d;
unit module Shell::DSL;

=begin pod
=NAME B<Shell::DSL> - Run and pipe commands from one to another like you would in Bash.

=DESCRIPTION
C<Shell::DSL> is a module that provides a shell-like experience for running external
commands (without shell's interpretation) and redirecting their I/O's. A command's
standard output can be captured, and commands (and Raku blocks) can be connected to
form a pipeline easily.

B<NOTE:> This module is not thread-safe: pipes are created as ordinary, inheritable
file descriptors, so commands spawned concurrently from other threads may inherit them.

B<Caveat:> It works on Linux. It doesn't work on macOS yet: pipelines pass pipe file
descriptors to child processes by inheritance, which the process spawning library used
by Rakudo (libuv) doesn't allow there. Although an implementation detail, this module
currently depends on Bash to connect the pipes and to set up user specified I/O
redirections for sub processes.

=SYNOPSIS
=begin code :lang<raku>
use Shell::DSL;
my @words;
shell :!pipefail, {
    .curl<-fsSL https://en.wikipedia.org/wiki/Special:Random>
      |> .xmllint(«--html --xpath '//*[name()!="script"]/text()' -», (:w2</dev/null>))
      |> .tr<-cs A-Za-z  \n>
      |> .tr<A-Z a-z>
      |> .sort
      |> .uniq<-c>
      |> .sort<-rn>
      |> .head<-30>
      |> pb({
          for .lines {
              my $match = $_ ~~ /\s* \d+ ' ' (\w+)$/;
              next if !$match;
              @words.push: $match[0];
              .put;
          }
      })
      |> .nl;
}
put();
my $i = (^@words).pick;
say "The word, '@words[$i]', is No. {$i+1} in the list.";
=end code

See I<examples/> for more usage examples.

=AUTHOR Jack Kuan <kjkuan@gmail.com>

=head1 COPYRIGHT AND LICENSE
Copyright 2020 Jack Kuan

This library is free software; you can redistribute it and/or modify it under the Artistic License 2.0.
=end pod

#TODO:
#  - allow redirecting from a string with <<<
#  - allow I/O redirection overrides when calling .run and .capture ?

use IO::PipeFD;

class Command   { ... }
class Pipeline  { ... }
class PipeBlock { ... }

#| Either a `Command` or a `PipeBlock`: anything that can be part of a `Pipeline`.
subset Pipeable of Any is export where Command|PipeBlock;

#| Thrown when a `Command` (or `Pipeline`) that is sunk or captured fails.
class CommandError is Exception is export {
    has Pipeable $.command;
    method message {
        "Command: {$!command.raku} failed with exit code {
            $!command ~~ Pipeline:D ?? $!command.parts».rc.raku !! $!command.rc
        }";
    }
}

# The status a process killed by SIGPIPE would have. A PipeBlock that tries to
# write to a pipe whose reader has gone away gets this as its exit status.
my constant SIGPIPE-STATUS = 128 + 13;

# Environment variables used to pass instructions to cmd-exec.sh.
my constant WRAPPER-VARS = <SHELL_DSL_STDIN SHELL_DSL_STDOUT SHELL_DSL_CLOSE SHELL_DSL_REDIRECTS>;

#| A `Command:D` captures all the info (path, arguments, environment variables..., etc.)
#| needed to execute an external command. A command's PID and exit status are also
#| stored in the `Command:D` at the end of its execution.
#|
#| A `Command:D` is usually created and executed once, usually on the spot, or as part of
#| a command `Pipeline:D`. There are a few ways to execute a command:
#|
#| 1. By sinking a `Command:D`.
#| 2. By calling its `run` method directly.
#| 3. By calling its `capture` method directly.
#| 4. By evaluating a `Command:D` in a boolean context.
#| 5. By evaluating a `Command:D` in a string context.
#| 6. By evaluating a `Command:D` in a numeric context.
#|
class Command does Callable is export {
    has Str:D $.path is required;  #= Path to the external command.
    has Str:D @.args;              #= Arguments to be passed to the command.
    has       %.envs is Map;       #= Environment variables for the command.
    has IO::Path $.dir;            #= Directory from which to execute the command.
    has Pair:D   @.redirects;
    #= I/O redirection spec, which is a list of `Pair`s, each denotes a redirection.

    has Int $!rc;                  # Exit code (or 128 + signal number) of the run.
    has Int $.pid;                 # Process ID of the run.
    has Pipeline $.pipeline;       #= The Pipeline instance this command is part of.
    has Proc::Async $!proc;

    method new(*@ (Str:D() $path, *@args), :@redirects = (), :%envs = %*ENV, :$dir = $*CWD) {
        self.bless(:$path, :args(@args».Str), :@redirects, :envs(%envs.Map), :dir($dir.IO));
    }

    method !reset(--> Nil) { $!rc = Int; $!pid = Int; $!pipeline = Pipeline; $!proc = Proc::Async }
    method clone(*%_ --> Command:D) {
        my $clone := callwith(|%_);
        $clone!reset;
        $clone
    }

    method gist(--> Str:D) { self.defined ?? ($!path, |@!args).join(' ') !! nextsame }
    method raku(--> Str:D) { self.defined ?? 'Command.new' ~ ($!path, |@!args).raku !! self.^name }

    method args      { @!args.List }
    method redirects { @!redirects.List }

    #| The exit status of the command's last execution.
    #| Greater than 128 means it's been killed by a signal, whose number you can get
    #| by subtracting 128 from the returned exit code.
    method rc(--> Int:D) {
        $!rc // fail "No exit code; command: {self.gist} has not yet been run!";
    }

    #| Run the command and wait for it to exit.
    method run(--> Command:D) {
        die "Invalid operation! Instead, run the pipeline the command is part of." with $!pipeline;
        run-parts(self);
        self
    }

    #| Run the command and return its captured STDOUT (text).
    method capture(Bool:D :$chomp = True, Bool:D :$check = True, Str:D :$encoding = 'utf8' --> Str:D) {
        die "Invalid operation! Instead, capture the pipeline the command is part of." with $!pipeline;
        capture-parts(self, self, :$chomp, :$check, :$encoding);
    }

    #| Same as `capture`.
    method CALL-ME(|c) { self.capture(|c) }

    #| Same as `capture`, except you can't pass arguments to it.
    method Str(Command:D: --> Str:D) { self.capture }

    #| Run the command if not already run, wait for it to exit, and return True if
    #| its exit status is successful; return False otherwise.
    method Bool(Command:D: --> Bool:D) {
        my $ = self.run unless self.started;
        self.rc == 0
    }

    #| Run the command if not already run, wait for it to exit, and return its exit status.
    method Numeric(Command:D: --> Int:D) {
        my $ = self.run unless self.started;
        self.rc
    }

    #| Run the command if not already run. Throws a `CommandError` exception if the command failed.
    method sink(--> Nil) {
        return unless self.DEFINITE;
        my $ = self.run unless self.started;
        CommandError.new(:command(self)).throw unless self.Bool;
    }

## --- Used by Pipeline and run-parts; consider these "protected" rather than public.

    # Protected implementation detail; do not use.
    method add-to-pipeline(Pipeline:D $p --> Nil) { $!pipeline = $p }

    # Protected implementation detail; do not use.
    # Spawn the command with its stdin / stdout connected to the given FDs, and
    # return a promise that's kept once the command exits.
    method spawn(Int :$stdin, Int :$stdout, :@close --> Promise:D) {
        my %env = %!envs;
        %env{WRAPPER-VARS}:delete;  # In case we are run by Shell::DSL ourselves.
        %env<SHELL_DSL_STDIN>     = $stdin  with $stdin;
        %env<SHELL_DSL_STDOUT>    = $stdout with $stdout;
        %env<SHELL_DSL_CLOSE>     = @close.join(' ') if @close;
        %env<SHELL_DSL_REDIRECTS> = translate-redirects(@!redirects) if @!redirects;

        # The bash wrapper is only needed when there's I/O to set up.
        my $wrap = $stdin.defined || $stdout.defined || @close || @!redirects;
        $!proc = Proc::Async.new(|($wrap ?? ('bash', cmd-exec()) !! Empty), $!path, |@!args);
        my $done = $!proc.start(:ENV(%env), :cwd($!dir));
        $done.then: -> $p {
            if $p.status ~~ Kept {
                my $proc = $p.result;
                $!pid = $proc.pid;
                $!rc  = $proc.signal ?? 128 + $proc.signal !! $proc.exitcode;
            } else {
                $!rc = 127;  # Failed to spawn.
            }
        }
    }

    # Protected implementation detail; do not use.
    method ready(--> Promise:D) { $!proc.ready }

    # Protected implementation detail; do not use.
    method started(--> Bool:D) { $!proc.defined }
## ---------------------------------------------------------------------------
}

#| A `Pipeline` is a `Command` made up of a sequence of `Command`s and `PipeBlock`s
#| connected via pipes (see `man 2 pipe`).
#|
class Pipeline is Command does Positional is export {
    has Pipeable:D @!parts handles <elems AT-POS EXISTS-POS>;

    #| You should create a `Pipeline:D` via the `|>` operator instead of calling `.new`.
    method new(*@operands) {
        # (a |> b) |> c  is the same as  a |> b |> c
        my @parts = @operands.map: { $_ ~~ Pipeline:D ?? |.parts !! $_ };
        die "A pipeline needs at least two parts." if @parts < 2;
        for @parts {
            die "Not a Command or PipeBlock: {.raku}" unless $_ ~~ Pipeable:D;
            die "{.gist} has been run! It can't be part of a pipeline." if .started;
        }
        self.bless(:path<pipeline>, :@parts);
    }

    submethod BUILD(:@!parts) { .add-to-pipeline(self) for @!parts }

    method clone(*%_ --> Pipeline:D) {
        my $clone := callwith(|%_);
        $clone!adopt(@!parts».clone);
        $clone
    }
    method !adopt(@parts) { @!parts = @parts; .add-to-pipeline(self) for @!parts }

    #| The `Command`s and `PipeBlock`s that make up the pipeline.
    method parts(--> List:D) { @!parts.List }

    method gist(--> Str:D) { self.defined ?? @!parts».gist.join(' |> ') !! nextsame }
    method raku(--> Str:D) { self.defined ?? @!parts».raku.join(' |> ') !! self.^name }

    #| Run the pipeline and wait for it to exit.
    method run(--> Pipeline:D) {
        run-parts(|@!parts);
        self
    }

    #| Run the pipeline, wait for it to exit and capture its STDOUT, which is
    #| that of the last part of the pipeline.
    method capture(Bool:D :$chomp = True, Bool:D :$check = True, Str:D :$encoding = 'utf8' --> Str:D) {
        capture-parts(self, |@!parts, :$chomp, :$check, :$encoding);
    }

    #| The exit status of the pipeline, which is that of its last part.
    method rc(--> Int:D) { @!parts[*-1].rc }

    #| Run the pipeline if not already run, wait for it to exit, and return
    #| `True` if the execution is successful; return `False` otherwise.
    #|
    #| When the `:pipefail` option of `&shell` is `True` (the default), a
    #| pipeline execution is successful only if ALL parts of the pipeline
    #| exit with a `0` status code.
    #|
    #| When `:pipefail` is `False`, a pipeline execution is successful as long
    #| as the exit status of the last part of the pipeline is 0.
    method Bool(Pipeline:D: --> Bool:D) {
        my $ = self.run unless self.started;
        ($*PIPEFAIL // True) ?? ?(@!parts.map(*.rc).all == 0) !! self.rc == 0
    }

    #| Run the pipeline if not already run, wait for it to exit, and return its
    #| exit status, which is that of its last part.
    method Numeric(Pipeline:D: --> Int:D) {
        my $ = self.run unless self.started;
        self.rc
    }

    # Protected implementation detail; do not use.
    method started(--> Bool:D) { so @!parts».started.any }
}

#| A block or callable that can be used in a `Pipeline` as a filter. Inside
#| the block, `$*IN` reads from the previous part of the pipeline, and `$*OUT`
#| writes to the next part. `$*IN` is also passed to the block as its argument,
#| so `.lines`, `.get`, `.slurp` ... etc. read from it.
class PipeBlock is export {
    has &.block is required;
    has Str  $.encoding;           #= Encoding for $*IN and $*OUT; undefined means binary.
    has Bool $.chomp;              #= Whether `$*IN` chomps the lines it reads.
    has Pipeline $.pipeline;       #= The Pipeline instance this block is part of.
    has Promise  $!promise;
    has          $!result;
    has Int      $!rc;

    #| You should create a `PipeBlock:D` by calling the `&pb` sub with a `Block`.
    method new(&block, Bool :$bin, Str :$enc, Bool:D :$chomp = True) {
        X::IO::BinaryAndEncoding.new.throw if $bin && $enc;
        self.bless(:&block, :encoding($bin ?? Str !! $enc // 'utf8'), :$chomp);
    }

    method clone(*%_ --> PipeBlock:D) {
        my $clone := callwith(|%_);
        $clone!reset;
        $clone
    }
    method !reset(--> Nil) { $!pipeline = Pipeline; $!promise = Promise; $!result = Nil; $!rc = Int }

    method gist(--> Str:D) { self.defined ?? 'pb { … }' !! nextsame }
    method raku(--> Str:D) { self.defined ?? 'pb { … }' !! self.^name }

    #| Run the block by itself (not as part of a pipeline) and wait for it to finish.
    method run(--> PipeBlock:D) {
        die "Invalid operation! Instead, run the pipeline the block is part of." with $!pipeline;
        run-parts(self);
        self
    }

    #| Run the block by itself (not as part of a pipeline) and return its captured STDOUT.
    method capture(Bool:D :$chomp = True, Bool:D :$check = True, Str:D :$encoding = 'utf8' --> Str:D) {
        die "Invalid operation! Instead, capture the pipeline the block is part of." with $!pipeline;
        capture-parts(self, self, :$chomp, :$check, :$encoding);
    }

    #| The value returned by the block.
    method result { await $!promise if $!promise; $!result }

    #| 0 if the block ran successfully; 141 (128 + SIGPIPE) if it stopped because
    #| it wrote to a pipe that nobody reads anymore; 1 if it threw an exception.
    method rc(--> Int:D) {
        $!rc // fail "No exit code; the block has not yet been run!";
    }

    method Bool(PipeBlock:D: --> Bool:D) {
        my $ = self.run unless self.started;
        self.rc == 0
    }
    method Numeric(PipeBlock:D: --> Int:D) {
        my $ = self.run unless self.started;
        self.rc
    }
    method sink(--> Nil) {
        return unless self.DEFINITE;
        my $ = self.run unless self.started;
    }

## --- Used by Pipeline and run-parts; consider these "protected" rather than public.

    # Protected implementation detail; do not use.
    method add-to-pipeline(Pipeline:D $p --> Nil) { $!pipeline = $p }

    # Protected implementation detail; do not use.
    # Run the block in another thread, with $*IN / $*OUT bound to the given pipe
    # FDs (or inherited from the caller if not given), which will be closed once
    # the block finishes.
    method spawn(Int :$stdin, Int :$stdout --> Promise:D) {
        my $caller-in  = $*IN;
        my $caller-out = $*OUT;
        my %enc = $!encoding.defined ?? (:enc($!encoding)) !! (:bin);
        my &block = &!block;
        $!promise = start {
            my $*IN  = $stdin.defined
                ?? IO::PipeReadFD.new(:fd($stdin), :$!chomp, |%enc) !! $caller-in;
            my $*OUT = $stdout.defined
                ?? IO::PipeWriteFD.new(:fd($stdout), |%enc) !! $caller-out;
            {
                # Closing the pipes is what lets the neighbouring parts of the
                # pipeline see EOF (or SIGPIPE), so make sure it always happens.
                LEAVE {
                    $*IN.close  if $stdin.defined;
                    $*OUT.close if $stdout.defined;
                }
                CATCH {
                    # Like a process being killed by SIGPIPE: the reader is gone,
                    # so whatever else we'd have written doesn't matter.
                    when X::IO::BrokenPipe { $!rc = SIGPIPE-STATUS }
                    default { $!rc = 1; .rethrow }
                }
                $!result = &block.count ?? block($*IN) !! block();
                $!rc = 0;
            }
        }
    }

    # Protected implementation detail; do not use.
    method started(--> Bool:D) { $!promise.defined }
}


# Run the given parts (Commands and PipeBlocks) connected via pipes: each
# part's stdout is connected to the next part's stdin with an OS pipe. The
# first part reads from our stdin and the last part writes to our stdout.
#
# Commands are run via a small bash wrapper (cmd-exec.sh), which knows how to
# take the pipe FDs we pass it via environment variables, set up the I/O
# redirections, and then exec the real command. PipeBlocks read from / write
# to the pipe FDs directly, in a thread of their own.
#
sub run-parts(*@parts --> Nil) {
    my @pipes = (make-pipe() for 1 ..^ @parts);  # @pipes[$i] connects @parts[$i] to @parts[$i+1]
    my @all-fds = @pipes.map(*.Slip);
    my sub stdin-of($i)  { $i > 0      ?? @pipes[$i - 1][0] !! Int }
    my sub stdout-of($i) { $i < @pipes ?? @pipes[$i][1]     !! Int }

    # The FDs used in this process by PipeBlocks shouldn't leak to any child.
    for @parts.kv -> $i, $part {
        next unless $part ~~ PipeBlock;
        set-cloexec($_) for (stdin-of($i), stdout-of($i)).grep(*.defined);
    }

    # Start the commands first, then close their ends of the pipes in this
    # process (otherwise they'd never see EOF), and only then start the blocks,
    # so that commands run *by* the blocks don't inherit those FDs.
    my @done;
    my @cmd-fds;
    {
        LEAVE close-fd($_) for @cmd-fds;  # Even if spawning fails.
        for @parts.kv -> $i, $part {
            next unless $part ~~ Command;
            @cmd-fds.append: (stdin-of($i), stdout-of($i)).grep(*.defined);
            @done.push: $part.spawn(:stdin(stdin-of($i)), :stdout(stdout-of($i)), :close(@all-fds));
        }
        await @parts.grep(Command)».ready;
    }
    for @parts.kv -> $i, $part {
        next unless $part ~~ PipeBlock;
        @done.push: $part.spawn(:stdin(stdin-of($i)), :stdout(stdout-of($i)));
    }

    # Wait for everything to finish before reporting any error, so that we
    # don't leave anything running behind.
    await Promise.allof(@done);
    for @done.grep({ .status ~~ Broken }) -> $p {
        $p.cause.rethrow;
    }
}

# Run the parts with an extra block at the end that collects the output.
sub capture-parts($what, *@parts, :$chomp, :$check, :$encoding --> Str:D) {
    my $output = Buf.new;
    my $collector = PipeBlock.new(:bin, { while .read -> $chunk { $output.append: $chunk } });
    run-parts(|@parts, $collector);
    CommandError.new(:command($what)).throw if $check && !$what.Bool;
    my $text = $output.decode($encoding);
    $chomp ?? $text.chomp !! $text
}

# A block that copies its stdin to a file.
sub file-writer(IO::Path:D $path, Bool :$append --> PipeBlock:D) {
    PipeBlock.new: :bin, {
        my $fh = $path.open(:bin, |($append ?? :a !! :w));
        LEAVE $fh.close;
        while .read -> $buf { $fh.write: $buf }
    }
}

# A block that copies a file to its stdout.
sub file-reader(IO::Path:D $path --> PipeBlock:D) {
    PipeBlock.new: :bin, {
        my $fh = $path.open(:r, :bin);
        LEAVE $fh.close;
        while $fh.read -> $buf { $*OUT.write: $buf }
    }
}

sub cmd-exec(--> Str:D) {
    state $path = ~%?RESOURCES<cmd-exec.sh>.IO.absolute;
}

sub sh-quote(Str() $s --> Str:D) {
    "'{$s.subst("'", Q/'\''/, :g)}'"
}

#| Translate a `Command`'s redirect notation to Bash's notation:
#|
#|   :w<file>  ⇒  >file       :w2<file>  ⇒  2>file      :w2(1)  ⇒  2>&1
#|   :a<file>  ⇒  >>file      :a2<file>  ⇒  2>>file
#|   :r<file>  ⇒  <file       :r3<file>  ⇒  3<file      :r(3)   ⇒  0<&3
#|   :2to1     ⇒  2>&1        :2to      ⇒  2>&1
#|
#| A `Str` or `IO::Path` value is a file; an `Int` value is a file descriptor.
sub translate-redirects(@redirects --> Str:D) {
    my %ops = w => '>', a => '>>', r => '<';
    @redirects.map(-> $spec {
        my $match = $spec ~~ Pair:D && $spec.key ~~ /^ (w|a|r|to) (\d*) $/
            or die "Invalid I/O redirection spec: {$spec.raku}";
        my ($kind, $n, $value) = ~$match[0], ~$match[1], $spec.value;
        if $kind eq 'to' {
            die "Invalid I/O redirection spec: {$spec.raku}" unless $value ~~ Int:D;
            "{+$value}>&{$n || 1}"
        } else {
            my $fd = $n || ($kind eq 'r' ?? 0 !! 1);
            if $value ~~ Str:D | IO::Path:D {
                $fd ~ %ops{$kind} ~ sh-quote(~$value)
            } elsif $value ~~ Int:D && $kind ne 'a' {
                $fd ~ %ops{$kind} ~ '&' ~ +$value
            } else {
                die "Invalid I/O redirection spec: {$spec.raku}"
            }
        }
    }).join(' ')
}


# The object passed to the block of `&shell`. Any method call on it that's
# not one of its own creates a `Command`; e.g., `.ls('-l')` creates a
# `Command` that runs `ls -l`.
class CommandShell is Mu is export {
    # We inherit from Mu rather than the implicit Any so that more method names are
    # available via the FALLBACK mechanism. Particularly, 'grep' can be fallback on.

    has IO::Path $.dir;  #= Directory commands are run from.
    has Str:D    %.env;  #= Environment variables for commands.

    submethod BUILD(:$dir = $*CWD, :%env = %*ENV) {
        $!dir = $dir.IO.absolute.IO;
        %!env = %env;  # A copy, so that .export doesn't change %*ENV
    }

    #| Change the execution directory for commands run via this shell.
    #| A relative path is relative to the current execution directory.
    method cd(IO() $path = $*HOME --> IO::Path:D) {
        my $dir = $path.is-absolute ?? $path !! $!dir.add($path);
        fail "Directory '$path' does not exist!" unless $dir.d;
        $!dir = $dir.absolute.IO;
    }

    #| Set environment variables for all subsequent commands run via this shell.
    method export(*%env-vars) {
        %!env ,= %env-vars;
    }

    # Common command names that would otherwise resolve to a built-in method
    # (on Mu, or provided by the Raku implementation itself) instead of
    # reaching FALLBACK.
    method basename(|c) { self.FALLBACK('basename', |c) }
    method dirname (|c) { self.FALLBACK('dirname',  |c) }
    method grep    (|c) { self.FALLBACK('grep',     |c) }
    method head    (|c) { self.FALLBACK('head',     |c) }
    method join    (|c) { self.FALLBACK('join',     |c) }
    method readlink(|c) { self.FALLBACK('readlink', |c) }
    method sort    (|c) { self.FALLBACK('sort',     |c) }
    method split   (|c) { self.FALLBACK('split',    |c) }
    method sum     (|c) { self.FALLBACK('sum',      |c) }
    method tail    (|c) { self.FALLBACK('tail',     |c) }

    method FALLBACK(Str:D $path, *@args, *%envs) {
        my @redirects = @args.grep: Pair;
        @args = @args.grep(* !~~ Pair) if @redirects;
        Command.new($path, @args, :@redirects, :envs(%(%!env, %envs)), :$!dir);
    }
}


#| Run the block with a `CommandShell` as its topic. Options:
#|
#|   :pipefail  - (default True) a pipeline fails if any of its parts fails.
#|   :dir       - initial execution directory for commands (default: $*CWD)
#|   :env       - environment variables for commands (default: %*ENV)
multi sub shell(&block, Bool:D :$pipefail = True, |c --> Nil) is export {
    my $*PIPEFAIL = $pipefail;
    sink block(CommandShell.new(|c));
}

#| Create a `PipeBlock` from a block so it can be used in a pipeline.
#| Options: `:bin` (binary I/O), `:enc` (encoding), `:!chomp` (don't chomp lines).
sub pb(&block, *%opts --> PipeBlock:D) is export { PipeBlock.new(&block, |%opts) }

#| `a |> b |> c` connects the STDOUT of each part to the STDIN of the next.
#| If the last operand is an `IO::Path`, the output is written to that file.
sub infix:«|>»(*@operands) is assoc<list> is export {
    if @operands[*-1] ~~ IO::Path:D {
        my $path = @operands.pop;
        my $last = @operands.pop;
        @operands.append: redirect-stdout($last, $path);
    }
    @operands == 1 ?? @operands[0] !! Pipeline.new(@operands)
}

#| `cmd <| 'file'.IO` redirects the STDIN of `cmd` (the first part, if it's a
#| pipeline) from the file.
sub infix:«<|»(Pipeable:D $p, IO::Path:D $path) is assoc<non> is tighter(&infix:«|>») is export {
    redirect-stdin($p, $path)
}

#| `cmd |>> 'file'.IO` appends the STDOUT of `cmd` (the last part, if it's a
#| pipeline) to the file.
sub infix:«|>>»(Pipeable:D $p, IO::Path:D $path) is assoc<non> is tighter(&infix:«|>») is export {
    redirect-stdout($p, $path, :append)
}

sub redirect-stdin(Pipeable:D $p, IO::Path:D $path) {
    given $p {
        when Pipeline:D  { Pipeline.new(redirect-stdin(.parts[0], $path), |.parts[1..*]) }
        when Command:D   { .clone(redirects => (|.redirects, :r(~$path))) }
        when PipeBlock:D { Pipeline.new(file-reader($path), $_) }
    }
}

sub redirect-stdout(Pipeable:D $p, IO::Path:D $path, Bool :$append) {
    given $p {
        when Pipeline:D  { Pipeline.new(|.parts[0..*-2], redirect-stdout(.parts[*-1], $path, :$append)) }
        when Command:D   { .clone(redirects => (|.redirects, ($append ?? :a(~$path) !! :w(~$path)))) }
        when PipeBlock:D { Pipeline.new($_, file-writer($path, :$append)) }
    }
}

#| `.ls<-l -a>` is the same as `.ls('-l', '-a')`; it appends to the command's arguments.
multi sub postcircumfix:<{ }>(Command:D $cmd, Iterable:D \args --> Command:D) is export {
    $cmd.clone(args => (|$cmd.args, |args.map(*.Str)))
}
multi sub postcircumfix:<{ }>(Command:D $cmd, \arg --> Command:D) is export {
    $cmd.clone(args => (|$cmd.args, arg.Str))
}
multi sub postcircumfix:<{ }>(Pipeline:D $cmd, Iterable:D \args) is export { die "Can't add arguments to a pipeline!" }
multi sub postcircumfix:<{ }>(Pipeline:D $cmd, \arg) is export { die "Can't add arguments to a pipeline!" }

# vim: syntax=raku ft=raku
