# dtplyr nesting generates the native call for other columns

    Code
      writeLines(deparse(dt_call(step), width.cutoff = 80L))
    Output
      setcolorder(funion(funion((.Primitive("::")(data.table, copy))(.marginplyr_source_DT_1)[, 
          `:=`(g = (.Primitive(":::")(marginplyr, margin_display_character))(g, preserve_factor_names = FALSE), 
              h = (.Primitive(":::")(marginplyr, margin_display_character))(h, preserve_factor_names = FALSE))][, 
          `:=`(..marginplyr_nest_1 = 1L)], (.Primitive("::")(data.table, copy))(.marginplyr_source_DT_1)[, 
          `:=`(g = (.Primitive(":::")(marginplyr, margin_display_character))(g, preserve_factor_names = FALSE))][, 
          `:=`(h = (.Primitive("::")(base, rep))("Total", (.Primitive("::")(base, length))(h)))][, 
          `:=`(..marginplyr_nest_5 = (.Primitive("::")(vctrs, vec_rep))(NA_character_, 
              (.Primitive("::")(base, length))(g)))][, `:=`(..marginplyr_nest_1 = 2L)], 
          all = TRUE), funion((.Primitive("::")(data.table, copy))(.marginplyr_source_DT_1)[, 
          `:=`(h = (.Primitive(":::")(marginplyr, margin_display_character))(h, preserve_factor_names = FALSE))][, 
          `:=`(g = (.Primitive("::")(base, rep))("Total", (.Primitive("::")(base, length))(g)))][, 
          `:=`(..marginplyr_nest_4 = (.Primitive("::")(vctrs, vec_rep))(NA_character_, 
              (.Primitive("::")(base, length))(g)))][, `:=`(..marginplyr_nest_1 = 3L)], 
          (.Primitive("::")(data.table, copy))(.marginplyr_source_DT_1)[, `:=`(g = (.Primitive("::")(base, 
              rep))("Total", (.Primitive("::")(base, length))(g)), h = (.Primitive("::")(base, 
              rep))("Total", (.Primitive("::")(base, length))(h)))][, `:=`(..marginplyr_nest_4 = (.Primitive("::")(vctrs, 
              vec_rep))(NA_character_, (.Primitive("::")(base, length))(g)), ..marginplyr_nest_5 = (.Primitive("::")(vctrs, 
              vec_rep))(NA_character_, (.Primitive("::")(base, length))(g)))][, `:=`(..marginplyr_nest_1 = 4L)], 
          all = TRUE), all = TRUE)[, .(data = (.Primitive("::")(base, list))((.Primitive(":::")(marginplyr, 
          restore_margin_cell_metadata))((.Primitive(":::")(data.table, as.data.table.list))((.Primitive("::")(base, 
          list))(g = ..marginplyr_nest_2, h = ..marginplyr_nest_3, v = v)), (.Primitive("(")(function () 
      value))(), ..marginplyr_nest_1)), g = (.Primitive("::")(vctrs, vec_slice))(g, (.Primitive("::")(base, 
          seq_len))((.Primitive("::")(base, min))((.Primitive("::")(vctrs, vec_size))(g), 
          1L))), h = (.Primitive("::")(vctrs, vec_slice))(h, (.Primitive("::")(base, seq_len))((.Primitive("::")(base, 
          min))((.Primitive("::")(vctrs, vec_size))(h), 1L)))), keyby = .(..marginplyr_nest_1, 
          ..marginplyr_nest_4, ..marginplyr_nest_5)][, `:=`(..marginplyr_nest_1 = NULL)][, 
          `:=`(..marginplyr_nest_4 = NULL, ..marginplyr_nest_5 = NULL)], c("g", "h", "data"
      ))

