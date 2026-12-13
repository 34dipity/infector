---
status: proposed
date: 2026-12-13
---

# Stop command groups when the campaign dies

## Context

[`SIGKILL` bypasses the interruption handlers](report-an-interrupted-campaign-and-end-by-its-signal.md).
On Linux a blocked suite still ran four seconds after infector died.
A looping mutant could outlive its deadline indefinitely.

## Decision

For each command the CLI starts a copy of itself as a guard.
The guard starts the command and watches a private socket.
Only the campaign holds the peer.
A [closed connection](https://pubs.opengroup.org/onlinepubs/9799919799/functions/recv.html) ends the command's group.
The guard observes exits with [`waitid` and `WNOWAIT`](https://pubs.opengroup.org/onlinepubs/9799919799/functions/waitid.html).
It [signals the group](https://pubs.opengroup.org/onlinepubs/9799919799/functions/kill.html) before it reaps the leader, while the group ID still belongs to that leader.

## Alternatives

A later campaign can't trust a saved process ID.
A separate installed helper would need to match the CLI in every installation.

## Consequences

Each command costs another process.
A descendant that leaves the group escapes cleanup.
Killing the guard itself can leave a command running.

## Confirmation

Send `SIGKILL` to infector alone during a build, a query, a baseline, and a mutant run.
Every group must end on macOS and Linux.
The next campaign must repeat only unfinished work.
Reconsider if guard startup dominates short runs.
