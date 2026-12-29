# Triage Labels

The skills speak in terms of two category roles and five state roles. Every triaged issue carries one category role and one state role. This file maps those roles to the actual label strings used in this repo's issue tracker.

## Category roles

| Label in mattpocock/skills | Label in our tracker | Meaning                                                               |
|----------------------------|----------------------|-----------------------------------------------------------------------|
| `bug`                      | `bug`                | Something is broken                                                   |
| `enhancement`              | `enhancement`        | New feature or improvement (including documentation and process work) |

## State roles

| Label in mattpocock/skills | Label in our tracker | Meaning                                   |
|----------------------------|----------------------|-------------------------------------------|
| `needs-triage`             | `needs-triage`       | Maintainer needs to evaluate this issue   |
| `needs-info`               | `needs-info`         | Waiting on reporter for more information  |
| `ready-for-agent`          | `ready-for-agent`    | Fully specified, ready for an AFK agent   |
| `ready-for-human`          | `ready-for-human`    | Requires human implementation             |
| `wontfix`                  | `wontfix`            | Will not be actioned                      |

When a skill mentions a role, use the corresponding label string from these tables.

Edit the right-hand column to match whatever vocabulary the repository actually uses.

## Beside `wontfix`

`known-silent` marks a call that returns a wrong value, or reads data unasked,
with no error or warning. [*Which defects are fixed*](triage.md#which-defects-are-fixed)
says when it is given.
