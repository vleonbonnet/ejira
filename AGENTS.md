# AGENTS.md - ejira

Syncs Org headings with Jira. `README.org` describes the synchronization, and `FORK.org` what this fork adds to upstream and why: read the section of what you change first.

## Commands

- Run the suite with the command in `FORK.org`, under "Tests". It must pass, and every file must compile without a warning, before merging.

## Boundaries

- Contact no Jira server. `ejira-e2e-test.el` writes to one: run it only when the user asks.
- Give every batch Emacs a new `--init-directory`. A lookup of a missing ID saves the ID index there, which is otherwise the user's own.
- This repository is public. Use invented projects, field IDs, names and addresses in code, tests, documents and commit messages.

## Conventions

- Send Jira a change only inside `ejira--jira-write`, from an item that the user confirmed in the review buffer.
- Replace what ox-jira exports in the `ejira-jira` backend. Do not redefine or advise ox-jira.
- Let `ejira-visit.el` require nothing beyond Emacs, and `ejira-links.el` nothing beyond Org.
- Describe in `FORK.org` each addition, with its options and reasons.
