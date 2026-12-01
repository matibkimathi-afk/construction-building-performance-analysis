# Generate a synthetic survey dataset on factors affecting building performance.
#
# The questionnaire design mirrors typical Kenyan construction-sector research:
# 20 Likert items (1 = strongly disagree ... 5 = strongly agree) measuring five
# latent factors, plus a 4-item building performance scale and respondent and
# building profile questions. No real survey responses are used.

set.seed(2024)
n <- 420

latent_names <- c("design", "materials", "workmanship", "maintenance", "compliance")
# Correlated latent factors (construction quality factors tend to move together)
Sigma <- matrix(0.25, 5, 5); diag(Sigma) <- 1
L <- chol(Sigma)
F <- matrix(rnorm(n * 5), n, 5) %*% L
colnames(F) <- latent_names

profile <- data.frame(
  respondent_id   = sprintf("R%03d", 1:n),
  region          = sample(c("Nairobi", "Central", "Coast", "Rift Valley", "Western", "Nyanza", "Eastern"),
                           n, replace = TRUE, prob = c(.25, .15, .12, .18, .1, .1, .1)),
  respondent_role = sample(c("Contractor", "Engineer", "Architect", "Quantity Surveyor", "Site Supervisor"),
                           n, replace = TRUE, prob = c(.35, .2, .15, .1, .2)),
  experience_yrs  = pmin(pmax(round(rnorm(n, 11, 6)), 1), 35),
  building_type   = sample(c("Residential", "Commercial", "Institutional"), n, replace = TRUE, prob = c(.5, .3, .2)),
  building_age_yrs = pmin(pmax(round(rexp(n, 1 / 12)), 1), 50),
  contractor_category = sample(paste0("NCA", 1:8), n, replace = TRUE)
)

to_likert <- function(x) as.integer(cut(x, breaks = c(-Inf, -1.3, -0.45, 0.35, 1.2, Inf), labels = 1:5))

items <- list(
  design      = c(D1 = "Structural drawings were complete and approved",
                  D2 = "Design accounted for site soil conditions",
                  D3 = "Architectural and structural designs were well coordinated",
                  D4 = "Design changes during construction were minimal"),
  materials   = c(M1 = "Materials met KEBS standards",
                  M2 = "Concrete mix ratios were tested and verified",
                  M3 = "Steel reinforcement was of specified grade",
                  M4 = "Materials were stored and handled properly on site"),
  workmanship = c(W1 = "Workers were NCA-accredited skilled workers",
                  W2 = "A qualified site supervisor was present daily",
                  W3 = "Construction followed approved drawings",
                  W4 = "Curing and quality checks were done as specified"),
  maintenance = c(X1 = "A maintenance plan exists for the building",
                  X2 = "Defects are repaired promptly",
                  X3 = "Drainage and roofing are inspected regularly",
                  X4 = "A budget is allocated for maintenance"),
  compliance  = c(C1 = "The project was registered with NCA",
                  C2 = "County inspections were carried out at each stage",
                  C3 = "Occupation certificate was issued before use",
                  C4 = "Building code requirements were enforced")
)

likert <- list()
for (f in names(items)) {
  for (code in names(items[[f]])) {
    loading <- runif(1, 0.65, 0.85)
    likert[[code]] <- to_likert(loading * F[, f] + sqrt(1 - loading^2) * rnorm(n))
  }
}
likert <- as.data.frame(likert)

# Building performance driven by the factors (true effects used for simulation)
age_effect <- -0.025 * profile$building_age_yrs
perf_latent <- 0.30 * F[, "design"] + 0.25 * F[, "materials"] + 0.35 * F[, "workmanship"] +
  0.20 * F[, "maintenance"] + 0.10 * F[, "compliance"] + age_effect + rnorm(n, 0, 0.7)
perf_latent <- as.numeric(scale(perf_latent))
perf_items <- sapply(1:4, function(i) to_likert(0.8 * perf_latent + 0.6 * rnorm(n)))
colnames(perf_items) <- c("P1", "P2", "P3", "P4")

survey <- cbind(profile, likert, perf_items)

# Realistic non-response: a few skipped items
for (k in 1:60) survey[sample(n, 1), sample(c(names(likert), "P1", "P2", "P3", "P4"), 1)] <- NA

dir.create("data", showWarnings = FALSE)
write.csv(survey, "data/building_performance_survey.csv", row.names = FALSE)

codebook <- rbind(
  do.call(rbind, lapply(names(items), function(f)
    data.frame(code = names(items[[f]]), construct = f, statement = unname(items[[f]])))),
  data.frame(code = c("P1", "P2", "P3", "P4"), construct = "performance",
             statement = c("The building has no visible structural cracks",
                           "The building serves its intended function well",
                           "Building services (water, electrical, drainage) work reliably",
                           "Occupants are satisfied with the building's condition"))
)
write.csv(codebook, "data/codebook.csv", row.names = FALSE)
cat("Wrote", nrow(survey), "responses and", nrow(codebook), "items\n")
