---
status: accepted
date: 2026-12-14
---

# Compare the exact mutation score with a threshold

## Context

Teams can use a [threshold](https://stryker-mutator.io/docs/stryker-js/configuration/#thresholds-object) to decide whether a campaign passes.
Rounding can place a borderline score on the wrong side.

## Decision

Divide kills by the sum of kills, survivors, and unreached mutants.
With `--min-score PCT`, compare the exact score with an inclusive decimal percentage.
Use integer cross multiplication.
Return status 1 if the score falls short.
If it meets the threshold, [inconclusive results](classify-unverifiable-runs-as-inconclusive.md) give status 2.
All other passing scores give status 0.
A zero denominator means no data.
Keep the existing status in that case.
Apply the decision only to completed campaigns.

## Alternatives

A script that reads a rounded score can disagree with the counts.
Changing [Stryker's display thresholds](export-the-stryker-report-schema.md) would couple presentation to the exit status.

## Consequences

A different threshold can change the outcome without a new measurement.
Omitting the option preserves the existing behavior.

## Confirmation

Check equality, endpoints, repeating fractions, and an interrupted campaign.
Reconsider if a score change alters journal reuse or the native exit code differs from the CLI's.
