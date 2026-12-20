# circuits-repl

An agent is a repl loop: read, evaluate, print, loop.

circuits-repl builds that spec on circuits
[Body](../circuits/src/Circuit/Machine.hs) — factored commit and emit
legs, speech acts with structural silence (`Said o | StandDown`), race
and await as seat compositions, and a free-agent-like mock bus as the
first oracle subject.

```bash
cabal build all
cabal run circuits-repl-axioma -- all
```

`repl-channel` owns one persistent cabal REPL behind a free-agent channel.
`bash-channel` owns one persistent `bash --noprofile --norc` shell behind a
free-agent channel: shell state persists across messages and identities,
commands are serialised, results are correlated to request ids and threaded
back, process death posts an `<exited> code` frame, and each command is framed
by a fresh 128-bit nonce in its status line so ordinary command output cannot
forge completion. `--timeout-ms` is a command-cancellation bound: expiry
terminates the shell process group and posts `status=timeout` with an
`<exited> code` frame; queued requests get explicit exit frames because shell
state is gone. A bus caller that stops waiting (detaches) does not cancel the
command: the shell keeps running, the result is still posted later, and queued
commands remain serialised. Create an empty scratch bus first:

```bash
mkdir -p /tmp/scratch-bus && touch /tmp/scratch-bus/log.jsonl
cabal run bash-channel -- --root /tmp/scratch-bus --name bash --channel bash --timeout-ms 60000
```

The design card lives at ~/coffee/loom/repl.md.
