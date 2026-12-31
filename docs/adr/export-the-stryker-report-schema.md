---
status: accepted
date: 2026-11-30
---

# Export the Stryker report schema

## Context

Mutation results need viewers and dashboards that infector doesn't build.
The decisive constraint is an existing, documented interchange format.

## Decision

Besides native JSON, infector writes Stryker's `mutation-testing-report-schema`, schema version `"2"`.
The mapping sends `killed` to `Killed`, `survived` to `Survived`, `not-reached` to `NoCoverage`, and `ignored` to `Ignored`.
The three inconclusive states become `RuntimeError` with the reason in `statusReason`.
Stryker counts `Timeout` as detected, so this mapping keeps the schema score equal to the native score.

## Alternatives

A native format alone needs a new viewer.
Mapping `timeout` to `Timeout` matches the names but makes the schema score exceed the native score.

## Consequences

Three different causes share `RuntimeError`, and readers need `statusReason` to tell them apart.

## Confirmation

The report test checks all seven native outcomes and compares the encoder's output with a fixture.
The CLI test reconstructs one multiline edit from both formats across a tab and a supplementary Unicode character.
`mise run check` checks that the fixture conforms to the [published Apache-2.0 schema](https://github.com/stryker-mutator/mutation-testing-elements/blob/72979e79b4e97591929b25f9b327b7509b591f69/packages/report-schema/src/mutation-testing-report-schema.json).
Reconsider if the schema gains a status for unverified runs.
