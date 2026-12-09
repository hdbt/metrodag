# diagnostics print their state, size advice and issues

    Code
      print(diagnose_metro_dag(p, width = 20))
    Output
      <metrodag_diagnostics> errors; <width> x <height> mm (pdf)
      Needs about <size> mm width at these node and line sizes.
       panel            type severity node other_node from   to
           1      edge_short    error <NA>       <NA>    A    B
           1      edge_short    error <NA>       <NA>    B    C
           1      edge_short    error <NA>       <NA>    C    D
           1 station_overlap    error    A          B <NA> <NA>
           1 station_overlap    error    B          C <NA> <NA>
           1 station_overlap    error    C          D <NA> <NA>

---

    Code
      print(diagnose_metro_dag(p, width = 85))
    Output
      <metrodag_diagnostics> clear; <width> x <height> mm (pdf)

