# Verification checks for the manuscript-aligned R pipeline.

if (!exists("occupnacy", inherits = TRUE) || !exists("Ext_col_data_network", inherits = TRUE)) {
  stop("Run run_all.R before verify_manuscript.R")
}

mcfadden <- function(model) {
  (model$null.deviance - model$deviance) / model$null.deviance
}

local_prey_y <- cbind(occupnacy$prey.occupany, occupnacy$n)
local_pred_y <- cbind(occupnacy$pred.occupany, occupnacy$n)
local_prey_full <- glm(local_prey_y ~ as.factor(productivity) + log.number.bottles + nghbr.connect + as.factor(predator), family = binomial(link = "logit"), data = occupnacy)
local_pred_full <- glm(local_pred_y ~ as.factor(productivity) + log.number.bottles + nghbr.connect + as.factor(predator), family = binomial(link = "logit"), data = occupnacy)

regional_prey_y <- cbind(Ext_col_data_network$prey.occupany, Ext_col_data_network$prey.absence)
regional_pred_y <- cbind(Ext_col_data_network$pred.occupany, Ext_col_data_network$pred.absence)
regional_prey_full <- glm(regional_prey_y ~ as.factor(productivity) + log.number.bottles + av.nghbr.connect + as.factor(predator), family = binomial(link = "logit"), data = Ext_col_data_network)
regional_pred_full <- glm(regional_pred_y ~ as.factor(productivity) + log.number.bottles + av.nghbr.connect + as.factor(predator), family = binomial(link = "logit"), data = Ext_col_data_network)

network_prey <- pred_network %>%
  dplyr::filter(is.finite(pred.prey.oc), is.finite(prey.oc), pred.prey.oc > 0, pred.prey.oc < 1, prey.oc > 0, prey.oc < 1)
network_pred <- pred_network %>%
  dplyr::filter(is.finite(pred.pred.oc), is.finite(pred.oc), pred.pred.oc > 0, pred.pred.oc < 1, pred.oc > 0, pred.oc < 1)
network_prey_model <- betareg::betareg(pred.prey.oc ~ prey.oc, data = network_prey)
network_pred_model <- betareg::betareg(pred.pred.oc ~ pred.oc, data = network_pred)
network_prey_r2 <- performance::r2(network_prey_model)$R2
network_pred_r2 <- performance::r2(network_pred_model)$R2

results <- tibble::tibble(
  check = c("local_prey", "local_pred", "regional_prey", "regional_pred", "network_prey", "network_pred"),
  r2 = c(mcfadden(local_prey_full), mcfadden(local_pred_full), mcfadden(regional_prey_full), mcfadden(regional_pred_full), network_prey_r2, network_pred_r2),
  manuscript = c(0.41, 0.61, 0.48, 0.71, 0.80, 0.85)
)
results <- results %>% dplyr::mutate(round_match = round(r2, 2) == round(manuscript, 2))
print(results)

if (!all(results$round_match)) {
  stop("One or more manuscript R2 checks did not match.")
}

cat("MANUSCRIPT_R2_VERIFICATION_PASSED\n")
