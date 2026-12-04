library(testthat)

make_checklist_test_data <- function() {
  bf <- data.frame(
    id = c("1", "missing"),
    family = c("Fabaceae", "NoMatchaceae"),
    group = c("Angiosperms", "Angiosperms"),
    origin = c("native", "native"),
    stringsAsFactors = FALSE
  )

  total <- data.frame(
    taxon.rank = c("species", "species", "species"),
    tax.check = c("high", "medium", "unknown"),
    tax.notes = c("", "", "not found"),
    scientificName = c("Acacia mangium", "Acacia mangium", "Unknown mystery"),
    scientificName.new = c("Acacia mangium", "Acacia mangium", "Unknown mystery"),
    scientificNameFull = c("Acacia mangium Willd.", "Acacia mangium Willd.", "Unknown mystery sp."),
    scientificNameAuthorship.new = c("Willd.", "Willd.", ""),
    species.new = c("Acacia mangium", "Acacia mangium", "Unknown mystery"),
    genus.new = c("Acacia", "Acacia", "Unknown"),
    family.new = c("Fabaceae", "Fabaceae", "NoMatchaceae"),
    group = c("Angiosperms", "Angiosperms", "Angiosperms"),
    id = c("bfo-1", "bfo-1", "bfo-missing"),
    originFile = c("GBIF.csv", "splink.csv", "JABOT.csv"),
    downloadedFrom = c("GBIF", "", "JABOT"),
    barcode = c("SP001", NA, NA),
    catalogNumber = c("C001", "C002", "C003"),
    associatedMedia = c(NA, NA, NA),
    numTombo = c("1", "2", "3"),
    collectionCode.new = c("SP", "SP", "SP"),
    recordedBy.new = c("Silva", "Souza", "Oliveira"),
    recordNumber = c("10", "11", "12"),
    year.new = c("2020", "2019", "2018"),
    yearIdentified.new = c("2021", "2020", "2019"),
    identifiedBy.new = c("A", "B", "C"),
    confidenceLocality = c("High", "Medium", "Low"),
    municipality.correct = c("Campinas", "Campinas", "Campinas"),
    locality = c("Bosque", "Parque", "Desconhecida"),
    stringsAsFactors = FALSE
  )

  list(total = total, bf = bf)
}

test_that("makeThreeChecklists writes catalog, extra, and invalid files", {
  fixture <- make_checklist_test_data()
  results_dir <- tempfile("checklists-")
  dir.create(file.path(results_dir, "total-treated"), recursive = TRUE)
  dir.create(file.path(results_dir, "checklist"), recursive = TRUE)

  uc_line <- makeThreeChecklists(
    Nome_UC = "Parque Teste",
    total = fixture$total,
    nome_file = "parque_teste",
    bf = fixture$bf,
    results_dir = results_dir,
    includeGenus = FALSE,
    includeFamily = FALSE
  )

  expect_s3_class(uc_line, "data.frame")
  expect_equal(nrow(uc_line), 1)
  expect_equal(uc_line$NumRecords, 3)
  expect_equal(uc_line$NumTaxons, 1)
  expect_equal(uc_line$NumSpecies, 1)
  expect_equal(uc_line$NumGenus, 1)
  expect_equal(uc_line$NumFamilies, 1)
  expect_equal(uc_line$NumOuro, 1)
  expect_equal(uc_line$NumNoMatch, 1)

  expect_true(file.exists(file.path(results_dir, "total-treated", "parque_teste.csv")))
  expect_true(file.exists(file.path(results_dir, "checklist", "parque_teste_catalogo.csv")))
  expect_true(file.exists(file.path(results_dir, "checklist", "parque_teste_extra.csv")))
  expect_true(file.exists(file.path(results_dir, "checklist", "parque_teste_nomesInvalidos.csv")))

  catalog <- read.csv(file.path(results_dir, "checklist", "parque_teste_catalogo.csv"), stringsAsFactors = FALSE)
  extra <- read.csv(file.path(results_dir, "checklist", "parque_teste_extra.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(catalog), 1)
  expect_equal(nrow(extra), 1)
  expect_equal(catalog$Gênero, "Acacia")

  unlink(results_dir, recursive = TRUE)
})

test_that("makeThreeChecklists returns zero counts when unwanted groups remain", {
  fixture <- make_checklist_test_data()
  fixture$total$group <- "Algae"
  fixture$total$family.new <- "Algaaceae"
  fixture$bf$family <- c("NoSuchFamily", "AnotherFamily")

  results_dir <- tempfile("checklists-filtered-")
  dir.create(file.path(results_dir, "total-treated"), recursive = TRUE)
  dir.create(file.path(results_dir, "checklist"), recursive = TRUE)

  uc_line <- makeThreeChecklists(
    Nome_UC = "UC Sem Plantas",
    total = fixture$total,
    nome_file = "uc_sem_plantas",
    bf = fixture$bf,
    results_dir = results_dir,
    includeAlgae = FALSE
  )

  expect_equal(uc_line$NumRecords, 3)
  expect_equal(uc_line$NumTaxons, 0)
  expect_equal(uc_line$NumSpecies, 0)
  expect_equal(uc_line$NumGenus, 0)
  expect_equal(uc_line$NumFamilies, 0)
  expect_equal(uc_line$NumNoMatch, 0)
  expect_true(file.exists(file.path(results_dir, "total-treated", "uc_sem_plantas.csv")))

  unlink(results_dir, recursive = TRUE)
})
