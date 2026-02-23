# AGENTS.md

## Scope
These instructions apply to the whole repository.

## Language
- Primary language: Babashka / Clojure.

## Run Checks After Changes
- After making code changes, run:
  - `bb repos.bb --root /home/anton/play`
- If the command fails:
  - fix the problem,
  - rerun the same check until it passes.

## Dependencies
- Do not add dependencies unless explicitly requested.
- If adding a dependency would be a better solution, mention it, but do not apply that change.

## Protected Functions
- Do not edit functions marked with metadata:
  - `{:llm/editable false}`
- If the optimal solution requires changing such a function, report it, but do not change it.
- Do not mark code written by the agent with:
  - `{:llm/editable false}`

## Code Style
- Prefer functional approach.
- Avoid large multi-purpose functions unless truly necessary.
- Optimize for readability: code is read much more often than written.
- Avoid using `declare`; fix forward-reference issues by moving function definitions before their use.
- Use `declare` only when reordering definitions is not reasonably possible.
