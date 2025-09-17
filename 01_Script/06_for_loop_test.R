for(i in 1:nrow(significant_results)) {
  
  variable_1 <- significant_results$var1[i]
  variable_2 <- significant_results$var2[i]
  
  # Print a header for each pair
  cat("\n\n")
  cat("============================================================\n")
  cat("Analysis for Pair:", i, "of", nrow(significant_results), "\n")
  cat("Variable 1:", variable_1, "\n")
  cat("Variable 2:", variable_2, "\n")
  cat("============================================================\n")
  
  # Use tryCatch to run the function and handle any errors
  tryCatch({
    # Attempt to run the function for this pair
    cat_assoc(df = complete_coded, var1 = variable_1, var2 = variable_2)
    
  }, error = function(e) {
    # This block runs only if an error occurs
    cat("*** ERROR for this pair: ", e$message, "***\n")
    cat("Skipping to the next pair.\n")
  }, warning = function(w) {
    # This block runs only if a warning occurs (optional)
    cat("*** WARNING: ", w$message, "***\n")
  })
  
  # Add a pause between plots (optional)
  if(i < nrow(significant_results)) {
    readline(prompt = "Press [Enter] to see the next analysis...")
  }
}

common_vars3 <- c("P1", "P2", "P3", "P4", "P5", "P7","P8")
walk(common_vars3, ~ {
  df_plot <- complete_coded %>%
    count(!!sym(.x), H3) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = H3)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    labs(
      x = .x,
      y = "Repondant",
      fill = "Durée de location"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xH3.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})
