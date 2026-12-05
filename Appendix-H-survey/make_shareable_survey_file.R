# Make a shareable version of the de-identified survey file, with every detail that could point to a project removed

# Usage: Rscript make_shareable_survey_file.R <input csv> <output folder>
# With no arguments it reads survey_analysis_deidentified.csv from the working directory and writes there.
#
# Why: the projects come from public registry listings, and in the de-identified file 41 of 45 rows are the only
# ones with their combination of country, registry and start year, so a row can be matched to a project.
#
# What it does:
# - keeps every column in its original position, so an analysis script that selects columns by number still runs;
#   a removed column keeps its place, is emptied (NA) and its header starts with "[removed]"
# - removes the submission time, country, feedstock, registry, years of experience, start year, capital raised,
#   financing sources, motivations (combined answer) and every free-text answer
# - replaces the respondent ID with R01-R45 in the same row order, and writes the ID key as a separate file that
#   stays private with the original data
# - replaces the free-text "Other" answer to the stage question with "Other"
# The ratings, stage, region, role, attention check, revenue shares and policy-programme ratings are kept: none of
# them is published anywhere, so they cannot be matched to a registry listing.

args <- commandArgs(trailingOnly = TRUE)
in_file <- if (length(args) >= 1) args[1] else "survey_analysis_deidentified.csv"
out_dir <- if (length(args) >= 2) args[2] else dirname(in_file)

d <- read.csv(in_file, check.names = FALSE)

# Check the file is the one this was written for (95 questions, in the Tally export's order)
stopifnot(ncol(d) == 95,
          names(d)[1] == "Respondent ID",
          names(d)[6] == "In which country is your project located?",
          startsWith(names(d)[26], "Approximately how much total capital"),
          names(d)[95] == "Do you have any other comments?")

# Columns removed, by number, with the reason
removed <- c(
  2,          # submission time
  6,          # country
  9:15,       # feedstock
  16:23,      # registry
  24,         # respondent's years of experience
  25,         # year the project began
  26,         # capital raised
  27:41,      # financing sources
  42,         # free text: one policy change
  51,         # free text: other barrier
  62,         # free text: other revenue source
  71,         # free text: other European initiative
  78,         # free text: other US initiative
  83,         # motivations, combined answer (includes free text)
  95          # free text: other comments
)

share <- d
for (i in removed) {
  share[[i]] <- NA
  names(share)[i] <- paste("[removed]", names(d)[i])
}

# Stage: keep the five listed options, collapse any free-text answer to "Other"
stage_options <- c("Listed on a carbon registry", "Registered on a carbon registry", "Under verification",
                   "Verified", "Issuing carbon removal credits (active)")
n_other <- sum(!is.na(d[[7]]) & !(d[[7]] %in% stage_options))
share[[7]][!is.na(d[[7]]) & !(d[[7]] %in% stage_options)] <- "Other"

# New respondent numbers in the same row order, and the key back to the original IDs
new_id <- sprintf("R%02d", seq_len(nrow(d)))
id_key <- data.frame(respondent = new_id, original_id = d[[1]])
share[[1]] <- new_id

out_share <- file.path(out_dir, "survey_analysis_shareable.csv")
out_key   <- file.path(out_dir, "survey_shareable_id_key_PRIVATE.csv")

# Write to temporary names first so a half-written file is never left under the final name
write.csv(share, paste0(out_share, ".tmp"), row.names = FALSE, na = "")
write.csv(id_key, paste0(out_key, ".tmp"), row.names = FALSE)
file.rename(paste0(out_share, ".tmp"), out_share)
file.rename(paste0(out_key, ".tmp"), out_key)

cat("Rows:", nrow(share), "| columns kept:", ncol(d) - length(removed), "| columns removed:", length(removed),
    "| free-text stage answers set to Other:", n_other, "\n")
cat("Wrote", out_share, "\nWrote", out_key, "(keep this one private, with the original data)\n")
