#!/usr/bin/env Rscript

# Dashboard Update and Git Push Script
# This script refreshes the website data and pushes changes to git

cat("\n========================================\n")
cat("Dashboard Update Script\n")
cat(paste("Started at:", Sys.time()), "\n")
cat("========================================\n\n")

# Set working directory
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(script)) setwd(dirname(normalizePath(script)))
if (!file.exists("update_site.R") || file.size("update_site.R") == 0) {
  # Dropbox can turn this folder into empty online-only placeholders. That
  # silently stopped the updates in April 2026.
  cat("❌ The project files are missing or empty. Is the folder available offline in Dropbox?\n")
  quit(status = 1)
}
cat("Working directory:", getwd(), "\n\n")

# Set locale for proper UTF-8 encoding (fixes Euro symbol issue in cron)
Sys.setlocale("LC_ALL", "en_US.UTF-8")
Sys.setenv(LC_ALL = "en_US.UTF-8") # also for the update script started below
cat("Locale set to:", Sys.getlocale("LC_ALL"), "\n\n")

# Load required packages
cat("Loading packages...\n")
suppressPackageStartupMessages({
  library(gert)
})

# Fetch new data and rebuild docs/data/ads.json
cat("\n--- Updating Data ---\n")
update_status <- system2(file.path(R.home("bin"), "Rscript"), "update_site.R")
# A failed source keeps its old data; the others are still worth publishing.
if (update_status != 0) cat("❌ At least one source failed, see above\n")

# Git operations
cat("\n--- Git Operations ---\n")

# Add the refreshed data only, never other files that happen to be around
invisible(git_add(c("archive", "docs")))
staged <- git_status(staged = TRUE)
cat("Files changed:", nrow(staged), "\n")

if (nrow(staged) > 0) {
  # Commit changes
  cat("Committing changes...\n")
  commit_msg <- paste("Auto-update dashboard:", Sys.Date())
  git_commit(commit_msg)
  cat("✅ Committed:", commit_msg, "\n")
  
  # Push to remote
  cat("Pushing to remote...\n")
  tryCatch({
    git_push()
    cat("✅ Pushed successfully!\n")
  }, error = function(e) {
    cat("❌ Error pushing to remote:", e$message, "\n")
    cat("Note: Make sure credentials are configured\n")
    quit(status = 1)
  })
} else {
  cat("ℹ️  No changes to commit\n")
}

cat("\n========================================\n")
cat(if (update_status == 0) "Script completed successfully!\n" else "Script completed, but not every source was updated\n")
cat(paste("Finished at:", Sys.time()), "\n")
cat("========================================\n")
if (update_status != 0) quit(status = 1)
