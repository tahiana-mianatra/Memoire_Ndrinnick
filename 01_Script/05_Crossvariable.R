#Input 

library(readxl)
library(tidyverse)
library(openxlsx)

#Coding complete_df
excel_path <- "C:/Users/Tahiana/Documents/Label_graph_dri.xlsx" # Replace with your actual file path

# Get sheet names
sheet_names <- excel_sheets(excel_path)

# Read all sheets into a named list
survey_labels <- map(setNames(sheet_names, sheet_names), 
                     ~read_excel(excel_path, sheet = .x))

common_vars <- intersect(names(complete_df), names(survey_labels))

complete_coded <- complete_df
for (var in common_vars) {
  # Get the code-to-label mapping for the current variable
  code_mapping <- survey_labels[[var]] %>%
    select(Code, French)  # Note: Now Code is first (the key for joining)
  
  # Join to replace codes with French labels
  complete_coded <- complete_coded %>%
    left_join(code_mapping, by = setNames("Code", var)) %>%  # Match codes to labels
    mutate(!!var := French) %>%  # Overwrite code column with labels
    select(-French)  # Drop the temporary French label column
}

#Cross Budget Profile
#Profil&destination x Budget
setwd("C:/Users/Tahiana/Documents/Cross")
complete_coded <- complete_coded %>%
mutate(P7 = factor(P7,
                   levels = c("Économique", "Standard / confortable", "Haut de gamme / luxe", "Écotourisme / aventure"),
                   ordered = TRUE))
complete_coded <- complete_coded %>%
  mutate(R5 = factor(R5,
                     levels = c("Moins de 40 €", "Entre 40 et 50 €", "Entre 50 et 60 €", "Entre 60 et 70 €", "Plus de 70 €", "Je ne connais pas les tarifs, mais je serais intéressé de recevoir une estimation.", "Je ne connais pas le prix journalier, car j’ai l’habitude de réserver un voyage en pack tout compris."),
                     ordered = TRUE))
common_vars3 <- c("P1", "P2", "P3", "P4", "P5", "P7", "H1")
walk(common_vars3, ~ {
  df_plot <- complete_coded %>%
    count(!!sym(.x), R5) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = R5)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(
      values = c(
        "Moins de 40 €"    = "#1b9e77",
        "Entre 40 et 50 €"  = "#d95f02",
        "Entre 50 et 60 €"  = "#7570b3",
        "Entre 60 et 70 €" = "#e7298a",
        "Plus de 70 €"    = "#66a61e",
        "Je ne connais pas les tarifs, mais je serais intéressé de recevoir une estimation." = "#440E03",
        "Je ne connais pas le prix journalier, car j’ai l’habitude de réserver un voyage en pack tout compris." = "#2749F5")
      )+
    labs(
      x = .x,
      y = "Share of respondents",
      fill = "Budget"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xR5.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})
# Profil&budget&lengthofstayxduration
complete_coded <- complete_coded %>%
  mutate(R3 = factor(R3,
                     levels = c("2 à 3 jours", "4 à 7 jours", "Plus d’une semaine", "Formule à la demande"),
                     ordered = TRUE))
common_vars3 <- c("P1", "P2", "P3", "P4", "P5", "P7","P8", "R5", "H3", "H1")
walk(common_vars3, ~ {
  df_plot <- complete_coded %>%
    count(!!sym(.x), R3) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = R3)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(
      values = c(
        "2 à 3 jours"    = "#1b9e77",
        "4 à 7 jours"  = "#d95f02",
        "Plus d’une semaine"  = "#7570b3",
        "Formule à la demande" = "#e7298a")
    )+
    labs(
      x = .x,
      y = "Repondant",
      fill = "Durée de location"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xR3.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})

# Profil&budgetxbooking preference
complete_coded <- complete_coded %>%
  mutate(A4 = factor(A4,
                     levels = c("Site internet officiel", "Plateforme de voyage (TripAdvisor, Booking…)", "Réseaux sociaux (Facebook, WhatsApp…)", "Agence locale sur place", "Recommandation d’un proche / hôtel", "Google Maps / avis Google", "Un peu de tout"),
                     ordered = TRUE))

common_vars3 <- c("P1", "P2", "P3", "P4", "P5", "P7", "R5")
walk(common_vars3, ~ {
  df_plot <- complete_coded %>%
    count(!!sym(.x), A4) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = A4)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(
      values = c(
        "Site internet officiel"    = "#1b9e77",
        "Plateforme de voyage (TripAdvisor, Booking…)" = "#d95f02",
        "Réseaux sociaux (Facebook, WhatsApp…)"  = "#7570b3",
        "Agence locale sur place" = "#e7298a",
        "Recommandation d’un proche / hôtel"    = "#66a61e",
        "Google Maps / avis Google" = "#440E03",
        "Un peu de tout." = "#2749F5")
    )+
    labs(
      x = .x,
      y = "Repondant",
      fill = "Préférence en reservation"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xA4.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})
#Profil&Budge&DurationtxDestination
common_vars3 <- c("P1", "P2", "P3", "P4", "P5", "P7", "R5")
complete_coded <- complete_coded %>%
  mutate(H1 = factor(H1,
                     levels = c("Antananarivo", "RN7 ( Antsirabe, Ranomafana, Fianarantsoa…)", "Côte Est (Tamatave, Pangalanes…)", "Nord (Diego, Nosy Be)", "Sud (Fort-Dauphin, Tuléar)", "Majunga"),
                     ordered = TRUE))
walk(common_vars3, ~ {
  df_plot <- complete_coded %>%
    count(!!sym(.x), H1) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = H1)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(
      values = c(
        "Antananarivo"    = "#1b9e77",
        "RN7 ( Antsirabe, Ranomafana, Fianarantsoa…)" = "#d95f02",
        "Côte Est (Tamatave, Pangalanes…)"  = "#7570b3",
        "Nord (Diego, Nosy Be)" = "#e7298a",
        "Sud (Fort-Dauphin, Tuléar)"    = "#66a61e",
        "Google Maps / avis Google" = "#440E03",
        "Majunga" = "#2749F5")
    )+
    labs(
      x = .x,
      y = "Repondant",
      fill = "Préférence en reservation"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xA4.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})

#Correlation test
cat_assoc <- function(df, var1, var2) {
  library(vcd)
  library(corrplot)
  
  # 1. Create contingency table
  tab <- table(df[[var1]], df[[var2]])
 tab <- tab[rowSums(tab) >= 5, , drop = FALSE]
tab <- tab[, colSums(tab) >= 5, drop = FALSE] 
  print(tab)
  
  # 2. Run chi-squared, fallback to Fisher if needed
  chi <- suppressWarnings(chisq.test(tab))  # suppress warning about low expected counts
  if(any(chi$expected < 5)) {
    test <- fisher.test(tab)
    cat("\nUsing Fisher's Exact Test (some expected counts < 5)\n")
  } else {
    test <- chi
    cat("\nUsing Chi-squared Test\n")
  }
  print(test)
  
  # 3. Association strength (Cramér’s V)
  assoc <- assocstats(tab)
  cat("\nCramér’s V:", assoc$cramer, "\n\n")
  
  # 4. Standardized residuals
  if(exists("chi") && !is.null(chi$residuals)) {
    resid <- chi$residuals
    cat("Standardized residuals (cells > |2| are interesting):\n")
    print(round(resid, 2))
    
    # Heatmap of residuals
    corrplot(resid, is.cor = FALSE, method = "color", 
             addCoef.col = "black", tl.col = "black", 
             tl.srt = 45, cl.pos = "b", number.cex = 0.8)
  }
}

#Test for Destination (H1) xRental duration (R3)
cat_assoc(complete_coded, "H1", "R3")

#Test for Destination (H1) x Budget (R5)
cat_assoc(complete_coded, "H1", "R5")

#Holiday duration (H3) x Rental duration(R3)
cat_assoc(complete_coded, "H3", "R3")

#Age (P2) x Destionation(H1)
cat_assoc(complete_coded, "P2", "H1")

#Type of tourist (P4) x Destination (H1)
cat_assoc(complete_coded, "P4", "H1")
#Type of tourist (P4) x Budget (R5)
cat_assoc(complete_coded, "P4", "R5")

#Status (P5) x Destination (H1)
cat_assoc(complete_coded, "P5", "H1")

#Check what is significant
vars <- intersect(names(complete_coded), Crosssigni$Code)
complete_analysis <- complete_coded[, vars]
pairs <- combn(names(complete_analysis), 2, simplify = FALSE)

# Run chi-squared for each pair
results <- map_dfr(pairs, \(v) {
  x <- complete_coded[[v[1]]]
  y <- complete_coded[[v[2]]]
  tbl <- table(x, y)
  test <- suppressWarnings(chisq.test(tbl))
  tibble(
    var1 = v[1],
    var2 = v[2],
    p_value = test$p.value,
    statistic = test$statistic
  )
})


results <- results %>% arrange(p_value)
significant_results <- subset(results, p_value < 0.05)

#Test for Destination (H1) xRental duration (R3)
cat_assoc(complete_coded, "H1", "A1")
