library("testthat")
library("neotoma2")
library("httptest")

context("`samples()` retrieves a data.frame of all data.")

# Only the first test is mocked (small downloads 4716 + 21007). The rest pull
# large downloads (0.9-1 MB each, plus a 13-dataset loop) that are too big to
# ship as fixtures, so they stay live and skip on CI (GitHub Actions).
httptest::with_mock_api({
  test_that("`samples` retrieve df.", {
    skip_on_cran()
    dl <- get_downloads(4716) %>% samples()
    singlechron <- testthat::expect_true({
      dl
      TRUE
    })
    # expect the return is a data frame
    testthat::expect_is(dl, "data.frame")
    testthat::expect_gt(nrow(dl), 0)
    # expect at least one row

    dl2 <- get_downloads(21007) %>% samples()
    testthat::expect_true({
      dl2
      TRUE
    })
    testthat::expect_is(dl2, "data.frame")
    testthat::expect_gt(nrow(dl2), 0)
  })
}) # end with_mock_api

test_that("Get the samples out of dataset 15692.", {
  skip_on_cran()
  skip_on_ci()
  df <- get_downloads(15692) %>% samples()
  testthat::expect_gt(nrow(df), 1)
  testthat::expect_is(df, "data.frame")
})

test_that("ggplot2 on samples", {
  skip_on_cran()
  skip_on_ci()
  my_datasets <- get_datasets(40945)
  my_sites <- get_downloads(my_datasets)
  my_counts <- neotoma2::samples(my_sites)
  aa <- my_counts %>%
    dplyr::filter(taxongroup == "Vascular plants") %>%
    group_by(age, ecologicalgroup) %>%
    dplyr::summarize(count = sum(value)) %>%
    ggplot2::ggplot() +
    ggplot2::geom_path(ggplot2::aes(
      x = age,
      y = count,
      color = ecologicalgroup
    ))
  testthat::expect_is(aa, "gg")
})

# Test that no duplicated sampleids exist for a variety of datasetids
# c(48891, 52833 52742) dups
datasetids <- c(
  41625, 46798, 48891, 47771,
  41620, 46689, 52833, 48756,
  52742, 46700, 47608, 46841,
  49238
)
for (i in datasetids) {
  test_that(paste0(
    "Duplicated sampleids for Dataset ID, ",
    i, " don't exist (in the APD)"
  ), {
    skip_on_cran()
    skip_on_ci()
    dl <- get_datasets(i) %>%
      get_downloads()
    my_counts <- samples(dl)
    assertthat::assert_that(!any(duplicated(my_counts)))
    counts <- my_counts %>%
      mutate(age_chr = ifelse(is.na(age), "__NA__",
        as.character(age)
      )) %>%
      pivot_wider(
        id_cols = age_chr,
        names_from = variablename,
        values_from = value,
        values_fn = sum,
        values_fill = NA
      ) %>%
      mutate(age = as.numeric(dplyr::na_if(age_chr, "__NA__"))) %>%
      select(-age_chr)

    counts <- counts %>%
      tryCatch(.data,
        error = function(e) e,
        warning = function(w) w
      )
    testthat::expect_false(any(duplicated(my_counts)))
    testthat::expect_false(is(counts, "warning"))
  })
}

test_that("Samples of all sites have the same nrow as the sites combined", {
  skip_on_cran()
  skip_on_ci()
  si <- get_sites(limit = 3)
  dl <- get_downloads(si)
  df1 <- nrow(samples(dl[[1]]))
  df2 <- nrow(samples(dl[[2]]))
  df3 <- nrow(samples(dl[[3]]))

  all_df <- nrow(samples(dl))
  testthat::expect_equal(all_df, df1 + df2 + df3)
})

test_that("samples() handles NA chronology orders without subscript errors", {
  make_cu <- function(chrons) {
    samp <- set_sample(
      sampleid = 1L,
      ages = data.frame(
        chronologyid = c(1L, 2L, 3L),
        age = c(100, 200, 300),
        agetype = c(
          "Calendar years AD/BC",
          "Calibrated radiocarbon years BP",
          "Calibrated radiocarbon years BP"
        ),
        stringsAsFactors = FALSE
      ),
      datum = data.frame(
        variablename = c("Taxon A", "Taxon B"),
        value = c(1, 2),
        stringsAsFactors = FALSE
      )
    )
    ds <- set_dataset(
      datasetid = 100L,
      samples = methods::new("samples", samples = list(samp))
    )
    methods::new(
      "collunit",
      collectionunitid = 15378L,
      chronologies = methods::new("chronologies", chronologies = chrons),
      datasets = methods::new("datasets", datasets = list(ds))
    )
  }

  # Date tie-breaker with a non-precedence ("Calendar years AD/BC") chronology
  cu_dates <- make_cu(list(
    set_chronology(
      chronologyid = 1L,
      isdefault = TRUE,
      modelagetype = "Calendar years AD/BC",
      dateprepared = as.Date("2014-06-01")
    ),
    set_chronology(
      chronologyid = 2L,
      isdefault = FALSE,
      modelagetype = "Calibrated radiocarbon years BP",
      dateprepared = as.Date("2024-01-01")
    ),
    set_chronology(
      chronologyid = 3L,
      isdefault = FALSE,
      modelagetype = "Calibrated radiocarbon years BP",
      dateprepared = as.Date("2025-01-01")
    )
  ))
  res_dates <- suppressWarnings(samples(cu_dates))
  testthat::expect_s3_class(res_dates, "data.frame")
  testthat::expect_equal(nrow(res_dates), 2)
  testthat::expect_true(all(res_dates$chronologyid == 3L))

  # ID tie-breaker when dateprepared is NA and another chronology has NA order
  cu_na_date <- make_cu(list(
    set_chronology(
      chronologyid = 1L,
      isdefault = FALSE,
      modelagetype = NA_character_,
      dateprepared = as.Date("2020-01-01")
    ),
    set_chronology(
      chronologyid = 2L,
      isdefault = TRUE,
      modelagetype = "Calendar years BP",
      dateprepared = as.Date(NA)
    ),
    set_chronology(
      chronologyid = 3L,
      isdefault = TRUE,
      modelagetype = "Calendar years BP",
      dateprepared = as.Date("2022-01-01")
    )
  ))
  res_na_date <- suppressWarnings(samples(cu_na_date))
  testthat::expect_s3_class(res_na_date, "data.frame")
  testthat::expect_equal(nrow(res_na_date), 2)
  testthat::expect_true(all(res_na_date$chronologyid == 3L))

  # All chronologies with NA order: warns about missing default chronologies
  # without triggering a max(-Inf) warning or recycling error.
  cu_all_na <- make_cu(list(
    set_chronology(
      chronologyid = 1L,
      isdefault = TRUE,
      modelagetype = "Calendar years AD/BC",
      chronologyname = "AD/BC default",
      dateprepared = as.Date(NA)
    ),
    set_chronology(
      chronologyid = 2L,
      isdefault = FALSE,
      modelagetype = "Calendar years AD/BC",
      chronologyname = "AD/BC secondary",
      dateprepared = as.Date(NA)
    )
  ))
  warnings_all_na <- character()
  res_all_na <- withCallingHandlers(
    samples(cu_all_na),
    warning = function(w) {
      warnings_all_na <<- c(warnings_all_na, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_equal(nrow(res_all_na), 2)
  testthat::expect_true(all(res_all_na$chronologyid == 1L))
  testthat::expect_true(any(grepl("no default chronologies", warnings_all_na)))
  testthat::expect_false(any(grepl("returning -Inf", warnings_all_na)))

  # Named chronology selection works when other chronologies have NA name
  cu_named <- make_cu(list(
    set_chronology(
      chronologyid = 1L,
      isdefault = TRUE,
      modelagetype = "Calendar years AD/BC",
      chronologyname = NA_character_,
      dateprepared = as.Date(NA)
    ),
    set_chronology(
      chronologyid = 2L,
      isdefault = FALSE,
      modelagetype = "Calendar years AD/BC",
      chronologyname = "AD/BC secondary",
      dateprepared = as.Date(NA)
    )
  ))
  res_named <- suppressWarnings(
    samples(cu_named, chronname = "AD/BC secondary")
  )
  testthat::expect_equal(nrow(res_named), 2)
  testthat::expect_true(all(res_named$chronologyid == 2L))
})
