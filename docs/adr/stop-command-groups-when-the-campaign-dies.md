---
status: proposed
date: 2026-12-13
---

# Stop command groups when the campaign dies

## Context

[`SIGKILL` bypasses the interruption handlers](report-an-interrupted-campaign-and-end-by-its-signal.md).
On Linux a blocked suite outlived infector by at least four seconds.

## Decision

The CLI starts a copy of itself to guard each command.
The guard ends the command's group when the [campaign's socket closes](https://pubs.opengroup.org/onlinepubs/9799919799/functions/recv.html).
The guard observes exits with [`waitid` and `WNOWAIT`](https://pubs.opengroup.org/onlinepubs/9799919799/functions/waitid.html).
It [signals the group](https://pubs.opengroup.org/onlinepubs/9799919799/functions/kill.html) before reaping the leader, while the leader reserves the group ID.

## Alternatives

Process IDs can recur.
A shared guard needs a protocol to transfer environments and descriptors.
Each guard can inherit both at launch.

## Consequences

On macOS, 27 short runs took a median of 5.12 seconds per campaign with guards and 4.26 without, over four trials each.
Cleanup depends on a live guard and group membership.

## Confirmation

Send `SIGKILL` to infector alone during builds, queries, baselines, and mutant runs on macOS and Linux.
Verify group exit and resumption of unfinished work.
Reconsider a shared guard if startup limits parallel throughput.
