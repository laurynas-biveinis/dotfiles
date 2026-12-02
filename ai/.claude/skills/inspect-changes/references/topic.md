# Review topic

This rule covers the files a skill names for a review topic; `<skill>` is
that skill's name. The skill writes `/tmp/<skill>-<topic>-state.md` before
any other topic file. The report is `/tmp/<skill>-<topic>.md` and other topic
files use `/tmp/<skill>-<topic>-<suffix>`.

Suffix the derived `<topic>` with the smallest free integer (`-2`, `-3`, …) if
any `/tmp/<skill>-<topic>*` file already exists, or if
`/tmp/<skill>-<p>-state.md` exists where `<p>` is `<topic>` cut at one of its
hyphens: that review may later write a file named like this review's report.
Apply that second test to the derived slug only; `<topic>-<n>` is free when no
`/tmp/<skill>-<topic>-<n>*` file exists. Compare names without regard to case,
since `/tmp` may be case-insensitive.

inspect-changes applies this rule through its reply script's `claim` command,
which creates the state file in the same step. It serializes one account's
claims only, so two accounts claiming overlapping topics at the same moment
can leave one review refused. A skill that applies the rule by hand checks
before it creates, so two of its reviews that start together can still take
colliding topics.
