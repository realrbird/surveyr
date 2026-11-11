# the print method runs

    Code
      print(svy_check(check_df(), target_list, base_weight = "bw"))
    Message
      v Ready to rake: no problems found.

---

    Code
      print(svy_check(bad, target_list, base_weight = "bw"))
    Message
      x 1 error must be fixed before raking.
      
      -- Errors 
      * Variable 'region' contains 1 missing value(s). Raking requires complete data
      on target variables.

