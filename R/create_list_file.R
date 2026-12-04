#' Select the best and additional records for each taxon
#'
#' Orders records according to locality confidence, identification confidence,
#' the presence of images, collection year, and identification year.  The first
#' record for each taxon in the ordered data frame is returned in `top`, while
#' up to `n` additional records are returned in `extra`.
#'
#' @param x A data frame containing at least `Táxon_completo`, `ConfiançaLoc`,
#'   `ConfiançaID`, `Imagens`, `AnoColeta`, and `AnoID` columns.
#' @param n Maximum number of additional records to return for each taxon.
#'   Defaults to 5.
#'
#' @return A named list with two data frames: `top`, containing one selected
#'   record per taxon, and `extra`, containing the additional records retained
#'   for each taxon.
#'
#' @details
#' Records are ranked in decreasing order of locality confidence,
#' identification confidence, image availability, collection year, and
#' identification year. If a record is missing a taxon name, it can be selected
#' as a separate group.
#' @export
top_records <- function(x, n = 5) {
    # Get best specimen/identification combo
    x <- x[order(x$ConfiançaLoc, x$ConfiançaID, !is.na(x$Imagens), as.numeric(x$AnoColeta), as.numeric(x$AnoID), na.last=F, decreasing = T),]
    # Split data into best record and not-best
    dup <- duplicated(x$Táxon_completo)
    res <- list(
        top = x[!dup,],
        extra = x[dup,]
    )
    # Select up to five non-best extra records
    if(nrow(res$extra) > 0) {
        sp <- split(res$extra, res$extra$Táxon_completo)
        sp <- lapply(sp, function(y) {
            if(nrow(y) > n) return(y[1:n,])
            else return(y)})
        res$extra <- do.call(rbind, sp)
    }

    # return
    res
}

#' Format occurrence records for a species-list table
#'
#' Converts the processed occurrence columns used by integraFlora into the
#' Portuguese-labelled columns displayed in exported species lists. The result
#' is sorted by complete taxon name.
#'
#' @param x A data frame of processed occurrence records. The function expects
#'   integraFlora columns such as `group`, `family.new`, `genus.new`,
#'   `species.new`, `scientificNameFull`, `originFile`, `downloadedFrom`, and
#'   the standard taxonomic and collection fields.
#' @param UC Conservation-unit identifier or name added to every output record.
#'
#' @return A data frame with one row per input record and columns for the
#'   conservation unit, taxonomic information, barcode, data source, collection,
#'   locality, and identification details.
#'
#' @details
#' Taxonomic and locality confidence levels are translated to Portuguese medals:
#' `unknown`/`None` becomes `Latão`, `low`/`Low` becomes `Bronze`,
#' `medium`/`Medium` becomes `Prata`, and `high`/`High` becomes `Ouro`.
#' @export
format_list <- function(x, UC) {
    finalList <- data.frame(
        UC = UC,
        Grupos = x$group,
        Família = x$family.new,
        Gênero = x$genus.new,
        Espécie =  sub("^.+ ","",x$species.new),
        Autor = x$scientificNameAuthorship.new,
        Táxon_completo = paste(toupper(x$family.new), x$scientificNameFull),
        Barcode = getBarcode(x),
        BD_Origem = getDataSource(x$originFile, x$downloadedFrom),
        Herbário = x$collectionCode.new,
        Coletor = x$recordedBy.new,
        Número_da_Coleta = x$recordNumber,
        Origem_FFBr = x$origin,
        AnoColeta = x$year.new,
        Identificador = x$identifiedBy.new,
        AnoID = x$yearIdentified.new,
        ConfiançaID = factor(x$tax.check, levels=c("unknown", "low", "medium", "high"), labels=c("Latão", "Bronze", "Prata", "Ouro")),
        ConfiançaLoc = factor(x$confidenceLocality, levels=c("None", "Low", "Medium", "High"), labels=c("Latão", "Bronze", "Prata", "Ouro")),
        Imagens = x$associatedMedia,
        Município = x$municipality.correct,
        Localidade = x$locality
    )
    finalList[order(finalList$Táxon_completo),]
}

#' Convert a formatted checklist to Darwin Core-style fields
#'
#' Reverses the Portuguese-labelled format produced by `format_list()` and
#' restores the field names used for occurrence-style processing. It also
#' removes authorship that is repeated inside `scientificName`.
#'
#' @param x A data frame returned by `format_list()` or with the same column
#'   names.
#' @return A data frame with Darwin Core-style columns including `family`,
#'   `genus`, `species`, `scientificName`, `barcode`, `recordedBy`, `year`, and
#'   locality fields. Repeated authorship is removed by
#'   `removeRepeatedAuthorship()`.
#' @export
reverseListFormatting <- function(x) {
    x <- data.frame(
        family = x$Família,
        genus = x$Gênero,
        species = paste(x$Gênero, x$Espécie),
        scientificName = sub("^[A-Z]+ ", "", x$Táxon_completo),
        scientificNameAuthorship = x$Autor,
        barcode = x$Barcode,
        collectionCode = x$Herbário,
        recordedBy = x$Coletor,
        recordNumber = x$Número_da_Coleta,
        year = x$AnoColeta,
        origin = x$Origem_FFBr,
        identifiedBy = x$Identificador,
        yearIdentified = x$AnoID,
        associatedMedia = x$Imagens,
        downloadedFrom = x$BD_Origem,
        municipality = x$Município,
        locality = x$Localidade
    )

    x <- removeRepeatedAuthorship(x)

    x
}

#' Identify the occurrence data source
#'
#' Infers a normalized data-source label from the origin file name and, when
#' necessary, the download location.
#'
#' @param x Character vector containing origin file names or paths.
#' @param d Character vector containing download locations or source names.
#'   Used as a fallback for identifying GBIF records.
#'
#' @return A character vector of the same length as `x`, with values such as
#'   `speciesLink`, `SiBBr`, `GBIF`, `JABOT`, `Reflora`,
#'   `Catalogo de Plantas das UCs do Brasil`, or `Outros`.
#'
#' @details
#' Tests are evaluated in this order: speciesLink/splink, SiBBr, GBIF, JABOT,
#' Reflora, and Catalogo. A record matching none of these patterns is labelled
#' `Outros`.
#' @export
getDataSource <- function(x, d) {
    ifelse(grepl("speciesLink|splink", x), "speciesLink",
    ifelse(grepl("SiBBr", x, fixed=T), "SiBBr",
    ifelse(grepl("GBIF", d, fixed=T), "GBIF",
    ifelse(grepl("JABOT", x, fixed=T), "JABOT",
    ifelse(grepl("Reflora", x, fixed=T), "Reflora",
    ifelse(grepl("Catalogo", x, fixed=T), "Catalogo de Plantas das UCs do Brasil",
    "Outros"))))))
}

#' Select a barcode-like identifier for each occurrence
#'
#' Chooses the preferred identifier from the barcode, catalog number, an
#' identifier embedded in associated media, or the tomb record number.
#'
#' @param x A data frame with `barcode`, `catalogNumber`, `associatedMedia`,
#'   and `numTombo` columns.
#'
#' @return A character vector containing the selected identifier for each
#'   record.
#'
#' @details
#' The selection order is: (1) `barcode`, (2) `catalogNumber` when it contains
#' letters, (3) the first alphanumeric-like identifier matching letters followed
#' by numbers in `associatedMedia`, and (4) `numTombo`. Missing values are not
#' replaced unless a later non-missing candidate is available.
#' @export
getBarcode <- function(x) {
    ifelse(!is.na(x$barcode), x$barcode,
    ifelse(grepl("[A-Z]+", x$catalogNumber), x$catalogNumber,
    ifelse(!is.na(x$associatedMedia), str_extract(x$associatedMedia, "[A-z]+[0-9]+"),
    x$numTombo)))
}

#' Rename export columns from processed corpus fields
#'
#' Reads the package's `data/names.csv` mapping, subsets the processed corpus
#' to fields listed in that file, and replaces internal column names with their
#' export names.
#'
#' @param corpus A data frame containing processed occurrence fields. Expected
#'   internal column names are the `name1` values in `data/names.csv`.
#'
#' @return A data frame whose selected columns have public export names from
#'   the `name2` column of `data/names.csv`. Missing `municipality` values are
#'   filled from the corresponding values in `corpus`.
#'
#' @details
#' The mapping file is read relative to the current working directory. It must
#' therefore be called from the package project directory or after setting the
#' working directory appropriately.
#' @export
formatRDS <- function(corpus) {
  ns <- read.csv("data/names.csv")

  rownames(ns) <- ns$name1
  ns <- ns[intersect(ns$name1, names(corpus)), ]
  out <- corpus[,ns$name1]
  names(out) <- ns$name2
  out$municipality[is.na(out$municipality)] <- corpus$municipality[is.na(out$municipality)]

  out
}

#' Make three checklist files formatted with
#'
#' Creates three checklist files for a given conservation unit: a main checklist
#' with all accepted records, an extra checklist with additional records, and a
#' third checklist of invalid or unmatched names. The function also provides a
#' summary of the number of records and taxa at the end.
#'
#' @param Nome_UC Name of the conservation unit.
#' @param total A data frame containing all records to be considered for the
#'   checklist.
#' @param uc_line An optional one-row data frame containing existing summary
#'   information for the conservation unit. If not provided, a new summary row
#'   will be created.
#' @param nome_file Base file name for the output files. Defaults to a slugified
#'   version of `Nome_UC`.
#' @param bf A data frame containing taxonomic and bibliographic information
#'   for matching and formatting records.
#' @param results_dir Directory where the results will be saved. Defaults to the
#'   `RESULTS_DIR` environment variable or "results" if not set.
#' @param includeAlgae Logical, should algae records be included?
#' @param includeBryophyta Logical, should bryophyte records be included?
#' @param includeFungi Logical, should fungi records be included?
#' @param includeSubspecies Logical, should subspecies be included in the
#'   checklist?
#' @param includeGenus Logical, should genus-level records be included?
#' @param includeFamily Logical, should family-level records be included?
#'
#' @return A one-row data frame summarizing the checklist for the conservation
#'   unit, with columns for the number of records, taxa, species, genera,
#'   families, and counts of records by identification confidence (Ouro, Prata,
#'   Bronze, Latão) and unmatched records.
#'
#' @details
#' The function first ensures the results directory exists, then processes the
#' `total` records to assign groups and remove unwanted taxa. It attempts to
#' identify and merge subspecies, genus, and family-level records as specified
#' by the inclusion flags. Finally, it formats the records for export, selects
#' the top records for each taxon, and writes the checklists to CSV files.
#' @export
makeThreeChecklists <- function(Nome_UC, total, uc_line = NULL,
                               nome_file = slug(Nome_UC), bf = NULL,
                               results_dir = Sys.getenv("RESULTS_DIR"),
                               includeAlgae = FALSE, includeBryophyta = FALSE,
                               includeFungi = FALSE, includeSubspecies = FALSE,
                               includeGenus = FALSE, includeFamily = FALSE) {
    if(results_dir == "") results_dir <- "results"

    if(is.null(uc_line)) {
        uc_line <- data.frame(name = Nome_UC, stringsAsFactors = FALSE)
    } else {
        uc_line <- uc_line[1, , drop = FALSE]
    }

    # load brazilian flora online
    if(is.null(bf)) {
        if (length(list.files("data-tmp/florabr","*.rds", recursive = T))>0) {
            bf <- load_florabr(data_dir = "data-tmp/florabr")
        } else {
            bf <- get_florabr(output_dir = "data-tmp/florabr")
        }
    }

    summary_names <- c("NumRecords", "NumTaxons", "NumSpecies", "NumGenus",
                       "NumFamilies", "NumOuro", "NumPrata", "NumBronze",
                       "NumLatao", "NumNoMatch")
    for(nm in summary_names) {
        if(!nm %in% names(uc_line)) uc_line[[nm]] <- NA
    }

    print(paste("Found", nrow(total), "records."))
    uc_line$NumRecords <- nrow(total)

    # Order occs
    total <- total[order(total$taxon.rank, total$tax.check,
                         total$scientificName.new,
                         as.numeric(total$year.new),
                         as.numeric(total$yearIdentified.new),
                         na.last = FALSE, decreasing = TRUE), ]

    # For records missing a group, try to find it from the family
    total <- getGroup(total, bf)
    write.csv(total, file.path(results_dir, "total-treated",
                               paste0(nome_file, ".csv")), na = "", row.names = FALSE)

    # Remove unwanted taxa
    groups <- c("Algae", "Bryophytes", "Fungi")
    not_accepted <- groups[c(!includeAlgae, !includeBryophyta, !includeFungi)]
    total <- subset(total, !group %in% not_accepted)

    if(nrow(total) == 0) {
        print(paste("No records for UC", Nome_UC,
                    "after removing unwanted taxa."))
        uc_line[, c("NumTaxons", "NumSpecies", "NumGenus", "NumFamilies",
                    "NumOuro", "NumPrata", "NumBronze", "NumLatao",
                    "NumNoMatch")] <- 0
        return(uc_line)
    }

    total$tax.check <- factor(total$tax.check,
                              levels = c("unknown", "low", "medium", "high"),
                              ordered = TRUE)

    # Select which taxon levels are valid
    invalid <- data.frame()
    species <- subset(total, taxon.rank == "species")
    subspecies <- subset(total, taxon.rank < "species")
    if(includeSubspecies) {
        species <- dplyr::bind_rows(species, subspecies)
    } else {
        sp <- unique(species$species.new)
        # If subspecies are not included, reformat them at species level
        if(nrow(subspecies) > 0) {
            subspecies <- formatTax(subspecies, tax.name = "species.new")
            subspecies$taxon.rank <- as.taxon.rank(subspecies$taxon.rank)
            species <- dplyr::bind_rows(species, subspecies[found(subspecies), ])
            if(any(not_found(subspecies))) {
                subspecies <- subspecies[not_found(subspecies), ]
                subspecies$scientificName.new <- subspecies$species.new
                subspecies$taxon.rank <- "species"
                species <- dplyr::bind_rows(species, subspecies)
            }
        }
    }

    final <- species

    if(includeGenus) {
        gen <- unique(species$genus.new)
        genus <- subset(total, taxon.rank == "genus" & !genus.new %in% gen)
        final <- dplyr::bind_rows(species, genus)
    } else {
        invalid <- dplyr::bind_rows(invalid,
                                    subset(total, taxon.rank == "genus"))
    }

    if(includeFamily) {
        fam <- unique(c(species$family.new, genus$family.new))
        family <- subset(total, taxon.rank == "family" & !family.new %in% fam)
        final <- dplyr::bind_rows(final, family)
    } else {
        invalid <- dplyr::bind_rows(invalid,
                                    subset(total, taxon.rank == "family"))
    }

    # Separate unmatched taxa
    nf <- not_found(final)
    if(any(nf)) {
        matched <- final[!nf, ]
        unmatched <- final[nf, ]
        unmatched$origin <- NA
        unmatched <- dplyr::bind_rows(invalid, unmatched)
        unmatched <- format_list(unmatched, Nome_UC)
        write.csv(unmatched,
                  file.path(results_dir, "checklist",
                            paste0(nome_file, "_nomesInvalidos.csv")),
                  na = "", row.names = FALSE)
        uc_line$NumNoMatch <- nrow(unmatched)
    } else {
        matched <- final
        uc_line$NumNoMatch <- 0
    }

    if(nrow(matched) == 0) {
        print(paste("No records for UC", Nome_UC,
                    "after removing invalid taxa."))
        uc_line[, c("NumTaxons", "NumSpecies", "NumGenus", "NumFamilies",
                    "NumOuro", "NumPrata", "NumBronze", "NumLatao")] <- 0
        return(uc_line)
    }

    # Get information from Flora e Funga do Brasil
    matched$fromBFO <- startsWith(matched$id, "bfo")
    ids <- ifelse(matched$fromBFO,
                  substr(matched$id, 5, nchar(matched$id)), NA)
    matches <- match(ids, bf$id)

    matched$origin <- bf$origin[matches]
    matched$group <- ifelse(is.na(bf$group[matches]) | bf$group[matches] == "",
                            matched$group, bf$group[matches])

    finalList <- format_list(matched, Nome_UC)

    # Get the best record and additional records for each taxon
    tops <- top_records(finalList)
    top <- tops$top
    bottom <- tops$extra

    print(paste("Found", nrow(top), "taxons."))
    uc_line$NumTaxons <- nrow(top)
    uc_line$NumSpecies <- length(unique(paste(top$Gênero, top$Espécie)))
    uc_line$NumGenus <- length(unique(top$Gênero))
    uc_line$NumFamilies <- length(unique(top$Família))
    uc_line$NumOuro <- sum(top$ConfiançaID == "Ouro")
    uc_line$NumPrata <- sum(top$ConfiançaID == "Prata")
    uc_line$NumBronze <- sum(top$ConfiançaID == "Bronze")
    uc_line$NumLatao <- sum(top$ConfiançaID == "Latão")

    if(nrow(top) > 0) {
        top <- top[order(top$Grupos, top$Táxon_completo), ]
        write.csv(top, file.path(results_dir, "checklist",
                                 paste0(nome_file, "_catalogo.csv")),
                  na = "", row.names = FALSE)
    }
    if(nrow(bottom) > 0) {
        bottom <- bottom[order(bottom$Grupos, bottom$Táxon_completo), ]
        write.csv(bottom, file.path(results_dir, "checklist",
                                   paste0(nome_file, "_extra.csv")),
                  na = "", row.names = FALSE)
    }

    uc_line
}
