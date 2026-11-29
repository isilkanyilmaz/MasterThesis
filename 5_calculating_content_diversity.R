library(dplyr)
library(jsonlite)

#LOADING DATA
viewing_events <- read.csv(
  "data_processed/viewing_events.csv",
  colClasses = c(video_id = "character"),
  stringsAsFactors = FALSE)

video_metadata <- read.csv(
  "data_processed/video_metadata.csv",
  colClasses = c(video_id = "character"),
  stringsAsFactors = FALSE)

sessions <- read.csv("data_processed/sessions.csv", stringsAsFactors = FALSE)

viewing_events$ParticipantID <- as.character(viewing_events$ParticipantID)

sessions$ParticipantID <- as.character(sessions$ParticipantID)

#CHECKING HOW MANY SCRAPED VIDEOS HAVE METADATA
print(table(video_metadata$status, useNA = "ifany"))

#EXTRACTING THE FIRST DIVERSIFICATION LABEL FOR EACH VIDEO TO CALCULATE CONTENT DIVERSITY
first_label <- function(x) {
  if (is.na(x) || x == "") return(NA_character_)
  
  labels <- tryCatch(fromJSON(x, simplifyVector = FALSE),
                     error = function(e) NULL)
  
  if (is.null(labels) || length(labels) == 0) return(NA_character_)
  
  label <- labels[[1]]
  
  #Taking into consideration that some TikTok labels may be stored as objects rather than text.
  if (is.list(label)) {
    if (!is.null(label$label)) {
      label <- label$label
    } else if (!is.null(label$name)) {
      label <- label$name
    } else {
      return(NA_character_)
    }
  }
  
  if (length(label) != 1 || is.na(label) || !is.character(label) ||
      trimws(label) == "") return(NA_character_)
  
  return(trimws(label))
}

video_metadata$content_category <- sapply(
  video_metadata$diversification_labels, first_label,
  USE.NAMES = FALSE)

#KEEPING ONLY VIDEOS WITH SUCCESSFUL SCRAPES WITH "OK" STATUS
video_categories <- video_metadata %>%
  filter(status == "ok") %>%
  arrange(desc(!is.na(content_category))) %>%
  distinct(video_id, .keep_all = TRUE) %>%
  select(video_id, content_category)

#MATCHING CONTENT CATEGORIES TO EVERY VIEWING EVENT
viewing_events_enriched <- viewing_events %>%
  left_join(video_categories, by = "video_id")

#CHECKING HOW MANY VIEWING EVENTS CAN BE CLASSIFIED
cat("Total viewing events:", nrow(viewing_events_enriched), "\n")
cat("Classifiable viewing events:",
    sum(!is.na(viewing_events_enriched$content_category)), "\n")
cat("Percentage classifiable:",
    round(mean(!is.na(viewing_events_enriched$content_category)) * 100, 1),
    "%\n")
#56.4% of all viewing events were categorized successfully

#COUNTING VIDEOS PER CATEGORY IN EACH SESSION PER PARTICIPANT
category_counts <- viewing_events_enriched %>%
  filter(!is.na(content_category)) %>%
  group_by(ParticipantID, session_id, content_category) %>%
  summarise(category_count = n(), .groups = "drop")

#CALCULATING SHANNON ENTROPY FOR EACH SESSION FOR CONTENT DIVERSITY 

category_counts <- category_counts %>%
  group_by(ParticipantID, session_id) %>%
  mutate(p = category_count / sum(category_count)) %>%
  ungroup()

session_diversity <- category_counts %>%
  group_by(ParticipantID, session_id) %>%
  summarise(
    content_diversity = -sum(p * log(p)),
    classifiable_videos = sum(category_count),
    number_of_categories = n(),
    .groups = "drop")

#MERGING DIVERSITY SCORES INTO THE PREVIOUSLY CREATED SESSIONS.CSV DATASET
#CREATING A NEW DATA SET CALLED SESSION_ENRICHED.CSV
sessions_enriched <- sessions %>%
  select(-content_diversity) %>%
  left_join(session_diversity, by = c("ParticipantID", "session_id"))

#SESSIONS WITH NO CLASSIFIABLE VIDEOS KEEP NA (NOT ZERO).
#SESSIONS WITH ONE CATEGORY HAVE SHANNON ENTROPY EQUAL TO ZERO.
cat("Total sessions:", nrow(sessions_enriched), "\n")
cat("Sessions with content diversity scores:",
    sum(!is.na(sessions_enriched$content_diversity)), "\n")
cat("Sessions without classifiable videos:",
    sum(is.na(sessions_enriched$content_diversity)), "\n")

summary(sessions_enriched$content_diversity)
#Content diversity score was calculated successfully for 26,989 out of 29,198.

#SAVING RESULTS
write.csv(viewing_events_enriched,
          "data_processed/viewing_events_enriched.csv", row.names = FALSE)

write.csv(sessions_enriched,
          "data_processed/sessions_enriched.csv", row.names = FALSE)
