library(testthat)

source(file.path("R", "classification_utils.R"))
source(file.path("R", "analise_textual.R"))
source(file.path("R", "validacao_overrides.R"))
source(file.path("R", "storage_db.R"))
source(file.path("R", "visualizacao_lacunas.R"))
source(file.path("R", "exportacao_relatorios.R"))

testthat::test_dir("tests/testthat")
