if(!require(integraFlora)) devtools::load_all()
library(plantR) # used for reading and cleaning occurrence data
library(stringr)
library(florabr)
source("config.R")

results_dir <- Sys.getenv("RESULTS_DIR")
if(results_dir == "") results_dir <- "results"

# Make sure results folders exist
if(!dir.exists(file.path(results_dir, "total"))) stop('Results dir not found')
if(!dir.exists(file.path(results_dir, "checklist"))) dir.create(file.path(results_dir, "checklist"))
if(!dir.exists(file.path(results_dir, "total-treated"))) dir.create(file.path(results_dir, "total-treated"))

# Clean results dir
clean_lists(results_dir)

# Data from previous runs
done <- read.csv(file.path(results_dir, "summary_getOccs.csv"))

# Select for treating: one or more records
has_records <- done$NumRecords > 0

# Apply selection
ucs <- done[has_records, ]

# Select a subset of UCs (for testing)
# ucs <- ucs[sample(1:nrow(ucs), 10), ]paste0(
(sample_size = nrow(ucs))

# If using sample, I want to remove sample from done
done <- subset(done, !name %in% ucs$name)
ucs$nome_file <- slug(ucs$name)

# Space for summary
ucs$NumTaxons <- NA
ucs$NumSpecies <- NA
ucs$NumGenus <- NA
ucs$NumFamilies <- NA
ucs$NumOuro <- NA
ucs$NumPrata <- NA
ucs$NumBronze <- NA
ucs$NumLatao <- NA
ucs$NumNoMatch <- NA

# Load information for brazilian flora
if (length(list.files("data-tmp/florabr","*.rds", recursive = T))>0) {
    bf <- load_florabr(data_dir = "data-tmp/florabr")
} else {
    bf <- get_florabr(output_dir = "data-tmp/florabr")
}

for(i in 1:sample_size){
    uc_data <- ucs[i,]
    Nome_UC <- uc_data$name
    print(paste("Getting data for UC:", slug(Nome_UC)))

    nome_file <- slug(uc_data$name)

    load(file=file.path(results_dir, "total", paste0(nome_file,".rda")))
    print(paste("Found", nrow(total), "records."))

    # Order occs
    total <- total[order(total$taxon.rank, total$tax.check,
                         total$scientificName.new,
                         as.numeric(total$year.new),
                         as.numeric(total$yearIdentified.new),
                         na.last = FALSE, decreasing = TRUE), ]

    # For records missing a group, try to find it from the family
    total <- getGroup(total, bf)

    write.csv(total, file.path(results_dir, "total-treated",
                               paste0(nome_file, ".csv")),
              na = "", row.names = FALSE)

    ucs[i,] <- makeThreeChecklists(
        Nome_UC = Nome_UC,
        total = total,
        uc_line = uc_data,
        nome_file = nome_file,
        bf = bf,
        checklist_dir = file.path(results_dir, "checklist"),
        includeAlgae = includeAlgae,
        includeBryophyta = includeBryophyta,
        includeFungi = includeFungi,
        includeSubspecies = includeSubspecies,
        includeGenus = includeGenus,
        includeFamily = includeFamily
    )
}

# Save summary
# total <- dplyr::bind_rows(done, ucs)
total <- ucs
total$nome_file <- NULL
total <- total[order(total$name),]
total$name <- shorten_uc_name(total$name)
write.csv(total, file.path(results_dir, "summary_treatOccs.csv"), row.names=FALSE)

print("Finished.")
