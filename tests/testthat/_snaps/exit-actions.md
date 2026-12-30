# functions registering an exit action or changing suspension

    Code
      cat(sort(sites), sep = "\n")
    Output
      coalesce_margin_interrupts: allowInterrupts, suspendInterrupts
      dplyr_auto_name: on.exit, suspendInterrupts
      duckdb_dynamic_pivot_probe: allowInterrupts, on.exit, suspendInterrupts
      duckdb_stored_macros: on.exit
      expand_with_margins: suspendInterrupts
      grouping_helpers_reach_sql: on.exit, suspendInterrupts
      inspect_grouping: suspendInterrupts
      nest_by_with_margins: suspendInterrupts
      nest_with_margins: suspendInterrupts
      nested_mask_thunk: on.exit
      observe_sent_query_resumption: base::on.exit
      plan_first_local_across: on.exit
      plan_summary_expressions: on.exit
      probe_share_dialect: on.exit, suspendInterrupts
      probe_share_dialect_answer: suspendInterrupts
      read_beside_held_keys: on.exit
      render_sent_query_sql: on.exit, suspendInterrupts
      sql_render_state: dbplyr::with_dialect
      sqlite_compute_name_resolves: suspendInterrupts
      sqlite_publish_destination: suspendInterrupts, tryCatch(finally = )
      sqlite_virtual_sources_clear: suspendInterrupts
      sqlite_with_compute_savepoint: allowInterrupts, suspendInterrupts
      summarise_with_margins: suspendInterrupts
      summarize_margin_union: on.exit
      summarize_with_margins: suspendInterrupts
      watch_for_absorption: allowInterrupts, on.exit, suspendInterrupts
      with_sent_query: on.exit, suspendInterrupts

