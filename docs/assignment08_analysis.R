library(tidyverse)
library(stringdist)

dir.create(
  "results/assign08",
  recursive = TRUE,
  showWarnings = FALSE
)

# Check that the original workshop has run

stopifnot(
  exists("create_trs_data"),
  exists("create_tea_data"),
  exists("deterministic_linkage"),
  exists("create_validation_set")
)

set.seed(42)

# ============================================================
# 1. HELPER FUNCTIONS
# ============================================================

prepare_records <- function(x) {
  x |>
    mutate(
      first_name_std = standardize_names(first_name),
      last_name_std = standardize_names(last_name),
      first_initial = substr(first_name_std, 1, 1),
      dob_std = as.Date(dob)
    )
}

standard_pairs <- function(x) {
  x |>
    select(record_id_a, record_id_b) |>
    distinct()
}

# Evaluate against the complete pair universe

evaluate_pairs <- function(predicted, truth, total_pairs) {
  
  predicted <- standard_pairs(predicted)
  truth <- standard_pairs(truth)
  
  tp <- nrow(inner_join(
    predicted, truth,
    by = c("record_id_a", "record_id_b")
  ))
  
  fp <- nrow(predicted) - tp
  fn <- nrow(truth) - tp
  tn <- total_pairs - tp - fp - fn
  
  precision <- if (tp + fp > 0) {
    tp / (tp + fp)
  } else {
    NA_real_
  }
  
  recall <- tp / (tp + fn)
  
  f1 <- if (2 * tp + fp + fn > 0) {
    2 * tp / (2 * tp + fp + fn)
  } else {
    NA_real_
  }
  
  tibble(
    links = nrow(predicted),
    tp = tp,
    fp = fp,
    fn = fn,
    tn = tn,
    precision = precision,
    recall = recall,
    f1 = f1,
    accuracy = (tp + tn) / total_pairs
  )
}

# Score candidate pairs

score_pairs <- function(
    a, b,
    weights = c(0.40, 0.30, 0.30),
    blocked = FALSE
) {
  
  pairs <- expand_grid(
    idx_a = seq_len(nrow(a)),
    idx_b = seq_len(nrow(b))
  )
  
  if (blocked) {
    pairs <- pairs |>
      filter(
        substr(a$last_name_std[idx_a], 1, 1) ==
          substr(b$last_name_std[idx_b], 1, 1)
      )
  }
  
  pairs |>
    mutate(
      record_id_a = a$record_id[idx_a],
      record_id_b = b$record_id[idx_b],
      
      last_name_sim = 1 - stringdist(
        a$last_name_std[idx_a],
        b$last_name_std[idx_b],
        method = "jw"
      ),
      
      first_name_sim = 1 - stringdist(
        a$first_name_std[idx_a],
        b$first_name_std[idx_b],
        method = "jw"
      ),
      
      dob_difference = abs(
        as.numeric(a$dob_std[idx_a]) -
          as.numeric(b$dob_std[idx_b])
      ),
      
      dob_sim = case_when(
        dob_difference == 0 ~ 1,
        dob_difference == 1 ~ 0.95,
        TRUE ~ 0
      ),
      
      match_score =
        weights[1] * last_name_sim +
        weights[2] * first_name_sim +
        weights[3] * dob_sim
    ) |>
    select(
      record_id_a,
      record_id_b,
      last_name_sim,
      first_name_sim,
      dob_sim,
      match_score
    )
}

# Enforce one-to-one links using greedy score ordering

one_to_one <- function(x) {
  
  x <- x |>
    arrange(
      desc(match_score),
      record_id_a,
      record_id_b
    )
  
  keep <- logical(nrow(x))
  used_a <- character()
  used_b <- character()
  
  for (i in seq_len(nrow(x))) {
    
    id_a <- x$record_id_a[i]
    id_b <- x$record_id_b[i]
    
    if (
      !(id_a %in% used_a) &&
      !(id_b %in% used_b)
    ) {
      keep[i] <- TRUE
      used_a <- c(used_a, id_a)
      used_b <- c(used_b, id_b)
    }
  }
  
  x[keep, ]
}

# ============================================================
# 2. GENERATE CORRUPTION SCENARIOS
# ============================================================

run_scenario <- function(rate) {
  
  set.seed(42)
  
  a <- create_trs_data(500) |>
    prepare_records()
  
  b <- create_tea_data(
    a,
    n = 500,
    num_matches = 100,
    corruption_rate = rate
  ) |>
    prepare_records()
  
  truth <- create_validation_set(
    a, b, num_matches = 100
  ) |>
    transmute(
      record_id_a = trs_record_id,
      record_id_b = tea_record_id
    )
  
  det <- deterministic_linkage(a, b)
  
  det_matches <- det$matches |>
    mutate(match_score = confidence) |>
    one_to_one()
  
  remaining_a <- a |>
    filter(
      !record_id %in% det_matches$record_id_a
    )
  
  remaining_b <- b |>
    filter(
      !record_id %in% det_matches$record_id_b
    )
  
  scores <- score_pairs(
    remaining_a, remaining_b
  )
  
  prob <- scores |>
    filter(match_score > 0.95) |>
    one_to_one()
  
  combined <- bind_rows(
    standard_pairs(det_matches),
    standard_pairs(prob)
  )
  
  metrics <- evaluate_pairs(
    combined,
    truth,
    nrow(a) * nrow(b)
  ) |>
    mutate(
      corruption_rate = rate,
      
      rule1 = sum(
        str_detect(det_matches$rule_applied, "Rule_1")
      ),
      
      rule2 = sum(
        str_detect(det_matches$rule_applied, "Rule_2")
      ),
      
      rule3 = sum(
        str_detect(det_matches$rule_applied, "Rule_3")
      ),
      
      probabilistic = nrow(prob),
      
      .before = 1
    )
  
  list(
    a = a,
    b = b,
    truth = truth,
    det = det_matches,
    remaining_a = remaining_a,
    remaining_b = remaining_b,
    scores = scores,
    prob = prob,
    combined = combined,
    metrics = metrics
  )
}

scenarios <- map(
  c(0.10, 0.20, 0.40),
  run_scenario
)

corruption_results <- map_dfr(
  scenarios, "metrics"
)

print(corruption_results, width = Inf)

write_csv(
  corruption_results,
  "results/assign08/corruption_results.csv"
)

# Use 20% corruption as the main experiment

base <- scenarios[[2]]

total_pairs <- nrow(base$a) * nrow(base$b)

truth <- base$truth

det_pairs <- standard_pairs(base$det)

# ============================================================
# 3. COMPLETE ANSWER KEY
# ============================================================

thresholds <- sort(unique(c(
  seq(0.70, 0.95, by = 0.05),
  0.99
)))

answer_key_comparison <- map_dfr(
  thresholds,
  function(t) {
    
    predicted <- base$scores |>
      filter(match_score >= t)
    
    old_key <- evaluate_pairs(
      predicted,
      slice_head(truth, n = 100),
      total_pairs
    )
    
    full_key <- evaluate_pairs(
      predicted,
      truth,
      total_pairs
    )
    
    combined <- evaluate_pairs(
      bind_rows(
        det_pairs,
        predicted |>
          one_to_one() |>
          standard_pairs()
      ),
      truth,
      total_pairs
    )
    
    tibble(
      threshold = t,
      original_recall = old_key$recall,
      full_key_recall = full_key$recall,
      recall_difference =
        full_key$recall - old_key$recall,
      original_f1 = old_key$f1,
      full_key_f1 = full_key$f1,
      combined_recall = combined$recall,
      combined_f1 = combined$f1
    )
  }
)

print(answer_key_comparison, width = Inf)

write_csv(
  answer_key_comparison,
  "results/assign08/answer_key_comparison.csv"
)

# ============================================================
# 4. BLOCKING EXPERIMENT
# ============================================================

unblocked <- base$scores

blocked <- score_pairs(
  base$remaining_a,
  base$remaining_b,
  blocked = TRUE
)

remaining_truth <- truth |>
  semi_join(
    unblocked,
    by = c("record_id_a", "record_id_b")
  )

unreachable <- remaining_truth |>
  anti_join(
    blocked,
    by = c("record_id_a", "record_id_b")
  )

evaluate_candidates <- function(scores, cutoff = 0.95) {
  
  selected <- scores |>
    filter(match_score > cutoff) |>
    one_to_one()
  
  evaluate_pairs(
    bind_rows(
      det_pairs,
      standard_pairs(selected)
    ),
    truth,
    total_pairs
  )
}

blocking_results <- bind_rows(
  evaluate_candidates(unblocked) |>
    mutate(
      method = "Unblocked",
      candidate_pairs = nrow(unblocked),
      unreachable_true_matches = 0,
      .before = 1
    ),
  
  evaluate_candidates(blocked) |>
    mutate(
      method = "Surname initial blocking",
      candidate_pairs = nrow(blocked),
      unreachable_true_matches = nrow(unreachable),
      .before = 1
    )
)

blocking_results <- blocking_results |>
  mutate(
    reduction_pct =
      100 * (1 - candidate_pairs / nrow(unblocked))
  )

print(blocking_results, width = Inf)

write_csv(
  blocking_results,
  "results/assign08/blocking_results.csv"
)

# ============================================================
# 5. DATA-DRIVEN WEIGHTS
# ============================================================

full_scores <- score_pairs(
  base$a,
  base$b
) |>
  left_join(
    truth |> mutate(true_match = TRUE),
    by = c("record_id_a", "record_id_b")
  ) |>
  mutate(
    true_match = replace_na(true_match, FALSE)
  )

estimate_weight <- function(field) {
  
  m_values <- full_scores[[field]][
    full_scores$true_match
  ]
  
  u_values <- full_scores[[field]][
    !full_scores$true_match
  ]
  
  # Smoothed exact-agreement probabilities
  
  m <- (
    sum(m_values == 1) + 0.5
  ) / (length(m_values) + 1)
  
  u <- (
    sum(u_values == 1) + 0.5
  ) / (length(u_values) + 1)
  
  tibble(
    field = field,
    m = m,
    u = u,
    log_weight = log(m / u)
  )
}

weight_results <- map_dfr(
  c(
    "last_name_sim",
    "first_name_sim",
    "dob_sim"
  ),
  estimate_weight
) |>
  mutate(
    normalized_weight =
      log_weight / sum(log_weight),
    
    original_weight = c(
      0.40, 0.30, 0.30
    )
  )

print(weight_results, width = Inf)

write_csv(
  weight_results,
  "results/assign08/weights.csv"
)

new_weights <- weight_results$normalized_weight

weighted_scores <- score_pairs(
  base$remaining_a,
  base$remaining_b,
  weights = new_weights
)

weight_comparison <- bind_rows(
  evaluate_candidates(unblocked) |>
    mutate(
      method = "Original weights",
      .before = 1
    ),
  
  evaluate_candidates(weighted_scores) |>
    mutate(
      method = "Data-driven weights",
      .before = 1
    )
)

print(weight_comparison, width = Inf)

write_csv(
  weight_comparison,
  "results/assign08/weight_comparison.csv"
)

# ============================================================
# 6. FULL THRESHOLD SENSITIVITY
# ============================================================

threshold_results <- map_dfr(
  seq(0.70, 0.99, by = 0.01),
  
  function(t) {
    
    selected <- weighted_scores |>
      filter(match_score >= t) |>
      one_to_one()
    
    evaluate_pairs(
      bind_rows(
        det_pairs,
        standard_pairs(selected)
      ),
      truth,
      total_pairs
    ) |>
      mutate(threshold = t, .before = 1)
  }
)

# Prioritize precision, then maximize recall

chosen <- threshold_results |>
  arrange(
    desc(precision),
    desc(recall),
    desc(threshold)
  ) |>
  slice(1)

chosen_threshold <- chosen$threshold

print(threshold_results, n = Inf, width = Inf)

cat("\nCHOSEN THRESHOLD\n")

print(chosen, width = Inf)

write_csv(
  threshold_results,
  "results/assign08/threshold_results.csv"
)

write_csv(
  chosen,
  "results/assign08/chosen_threshold.csv"
)

threshold_plot <- threshold_results |>
  select(threshold, precision, recall, f1) |>
  pivot_longer(
    -threshold,
    names_to = "metric",
    values_to = "value"
  ) |>
  ggplot(
    aes(
      threshold,
      value,
      color = metric,
      linetype = metric
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  geom_vline(
    xintercept = chosen_threshold,
    linetype = "dashed"
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Record Linkage Threshold Sensitivity",
    subtitle = paste(
      "Selected threshold:",
      chosen_threshold
    ),
    x = "Match score threshold",
    y = "Performance",
    color = "Metric",
    linetype = "Metric"
  ) +
  theme_minimal()

ggsave(
  "results/assign08/threshold_plot.png",
  threshold_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# ============================================================
# 7. FINAL MATCHES AND REVIEW BAND
# ============================================================

final_prob <- weighted_scores |>
  filter(match_score >= chosen_threshold) |>
  one_to_one()

final_pairs <- bind_rows(
  det_pairs,
  standard_pairs(final_prob)
)

# Review pairs within 0.10 below the threshold

review_lower <- max(
  0.70,
  chosen_threshold - 0.10
)

review_pairs <- weighted_scores |>
  filter(
    match_score >= review_lower,
    match_score < chosen_threshold,
    
    !record_id_a %in% final_prob$record_id_a,
    !record_id_b %in% final_prob$record_id_b
  )

review_true <- review_pairs |>
  semi_join(
    truth,
    by = c("record_id_a", "record_id_b")
  )

n_review <- nrow(review_pairs)
n_review_true <- nrow(review_true)

review_summary <- tibble(
  lower_threshold = review_lower,
  upper_threshold = chosen_threshold,
  review_pairs = n_review,
  true_matches = n_review_true,
  false_matches = n_review - n_review_true,
  
  correct_share = if (n_review > 0) {
    n_review_true / n_review
  } else {
    NA_real_
  }
)

print(review_summary, width = Inf)

write_csv(
  review_summary,
  "results/assign08/review_summary.csv"
)

# ============================================================
# 8. FALSE POSITIVE AND FALSE NEGATIVE DIAGNOSTICS
# ============================================================

final_full_scores <- full_scores |>
  mutate(
    match_score =
      new_weights[1] * last_name_sim +
      new_weights[2] * first_name_sim +
      new_weights[3] * dob_sim
  )

fn_pairs <- truth |>
  anti_join(
    final_pairs,
    by = c("record_id_a", "record_id_b")
  )

fp_pairs <- final_pairs |>
  anti_join(
    truth,
    by = c("record_id_a", "record_id_b")
  )

diagnose_errors <- function(pairs, error_type) {
  
  pairs |>
    left_join(
      final_full_scores |>
        select(
          record_id_a,
          record_id_b,
          last_name_sim,
          first_name_sim,
          dob_sim,
          match_score
        ),
      by = c("record_id_a", "record_id_b")
    ) |>
    mutate(
      error_type = error_type,
      
      cause = case_when(
        error_type == "False positive" ~
          "Unrelated records with similar fields",
        
        last_name_sim < 1 ~
          "Surname typo",
        
        first_name_sim < 1 ~
          "First-name abbreviation",
        
        dob_sim < 1 ~
          "Date corruption",
        
        TRUE ~
          "Competing or excluded match"
      ),
      
      weakest_field = case_when(
        last_name_sim <= first_name_sim &
          last_name_sim <= dob_sim ~ "Last name",
        
        first_name_sim <= dob_sim ~ "First name",
        
        TRUE ~ "Date of birth"
      )
    )
}

fn_details <- diagnose_errors(
  fn_pairs, "False negative"
)

fp_details <- diagnose_errors(
  fp_pairs, "False positive"
)

error_details <- bind_rows(
  fn_details,
  fp_details
)

error_causes <- error_details |>
  count(error_type, cause)

# Public examples contain similarities, not names or IDs

error_examples <- error_details |>
  group_by(error_type) |>
  slice_head(n = 10) |>
  ungroup() |>
  select(
    error_type,
    last_name_sim,
    first_name_sim,
    dob_sim,
    match_score,
    weakest_field,
    cause
  )

print(error_causes, n = Inf)

print(error_examples, n = Inf, width = Inf)

write_csv(
  error_causes,
  "results/assign08/error_causes.csv"
)

write_csv(
  error_examples,
  "results/assign08/error_examples.csv"
)

# ============================================================
# 9. DETERMINISTIC VS PROBABILISTIC
# ============================================================

method_results <- bind_rows(
  evaluate_pairs(
    det_pairs,
    truth,
    total_pairs
  ) |>
    mutate(
      method = "Deterministic only",
      .before = 1
    ),
  
  evaluate_pairs(
    final_prob,
    truth,
    total_pairs
  ) |>
    mutate(
      method = "Probabilistic only",
      .before = 1
    ),
  
  evaluate_pairs(
    final_pairs,
    truth,
    total_pairs
  ) |>
    mutate(
      method = "Combined",
      .before = 1
    )
)

print(method_results, width = Inf)

write_csv(
  method_results,
  "results/assign08/method_results.csv"
)

# ============================================================
# 10. DOWNSTREAM ESTIMATION BIAS
# ============================================================

downstream_results <- method_results |>
  filter(method %in% c(
    "Deterministic only",
    "Combined"
  )) |>
  transmute(
    method,
    true_population = nrow(truth),
    estimated_population = links,
    upward_error = fp,
    downward_error = fn,
    net_bias = fp - fn,
    relative_bias_pct =
      100 * (links - nrow(truth)) / nrow(truth),
    
    direction = case_when(
      net_bias > 0 ~ "Overestimate",
      net_bias < 0 ~ "Underestimate",
      TRUE ~ "No net count bias"
    )
  )

print(downstream_results, width = Inf)

write_csv(
  downstream_results,
  "results/assign08/downstream_results.csv"
)

# ============================================================
# 11. PROBABILISTIC CONTRIBUTION
# ============================================================

contribution <- evaluate_pairs(
  final_prob,
  truth,
  total_pairs
) |>
  transmute(
    additional_true_matches = tp,
    additional_false_matches = fp
  )

print(contribution)

write_csv(
  contribution,
  "results/assign08/contribution.csv"
)

cat("\nASSIGNMENT 8 ANALYSIS COMPLETE\n")
cat("Aggregate results saved in results/assign08/\n")