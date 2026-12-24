---
status: accepted
---

# Build and render generated SQL layers directly

marginplyr can write a projection, rename, order or constant filter into a
dbplyr query object itself, in place of the dplyr verb, and renders a finished
query through a path of its own. Both read the fields of dbplyr's query
classes, which dbplyr does not document as an interface (#2161).

## Context

A Margin operation on a SQL input adds many small layers. A dplyr verb runs a
tidy evaluation, and a trial layer per expression, to learn what its caller
wrote; a generated layer already holds its column names and expressions. A
render asks the backend for its whole translation table again for every layer.
#2161 holds the measurements.

## Decision

1. `R/sql-layers.R` builds a layer directly, and `R/sql-render.R` renders one,
   where they know the fields and class involved. A query whose outermost layer
   is not known goes to the dplyr verb, one holding such a layer anywhere goes
   whole to `dbplyr::sql_render()`, and a known layer of a kind they do not
   write goes to `dbplyr::sql_build()`.
2. The names of dbplyr's query classes and fields are listed in
   `sql_known_layer()`. A query of another class, or holding another field, is
   one marginplyr does not know.
3. Only functions dbplyr exports are called. `:::` is not used.
4. The SQL text and the conditions are dbplyr's own.
   `test-sql-layers.R` asks dbplyr or the verb for each and compares, over
   every kind of layer the two files write.
5. A connection that is a reference object is left to dbplyr, because a render
   carries its state as an attribute of the connection.

## When dbplyr changes

| what changes | what happens |
|---|---|
| a query gains a field | dbplyr's own render takes over, and the verb for a layer on that query |
| a query class is renamed | dbplyr's own render takes over, and the verb for a layer on that query |
| a field is renamed or changes its meaning | `test-sql-layers.R` fails |
| dbplyr writes other SQL for the same query | `test-sql-layers.R` fails |

The first two cost speed and no answer. The last two are why the comparison is
with the dbplyr installed rather than with stored text.

## Considered options

- **Leave every layer to dplyr's verbs.** It depends on nothing undocumented,
  at the cost #2161 measured.
- **Write the SQL text without dbplyr.** Each dialect's clauses would be a
  second copy of dbplyr's.
- **Keep rendered SQL or translations with the result.** A connection's options
  and dialect can change between renders, so a kept text can be out of date.
- **Ask dbplyr to cache its translation table.** It would help every dbplyr
  user, and it does not help the layers' construction or a dbplyr already
  released.
- **Render only when the caller collects.** A refusal would move from the verb
  to the collection.
