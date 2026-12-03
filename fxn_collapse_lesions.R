# to deal with lesion and trim only occuring on same day
#
#

library(dtplyr)

fxn_collapse_lesions <- function(data,
                                 farm_col = location_event,
                                 id_col = id_animal,
                                 date_col = date_event,
                                 lesions) {
  # data set to summarize lesion so only 1 row/date event - computed from
  # the ORIGINAL, uncollapsed data so a cow with multiple different
  # lesions coded on the same day (e.g. white line disease AND digital
  # dermatitis at the same exam) keeps every distinct lesion type. This
  # must run BEFORE the trimonly-based row reduction below - previously
  # `data` was reassigned to an already-one-row-per-date subset first, so
  # this max() union ended up computed over a single row per date instead
  # of all of that date's rows, silently dropping any lesion type that
  # wasn't on the one row slice_min happened to keep.
  data_sum <- data |>
    lazy_dt() |>
    group_by({{ farm_col }}, {{ id_col }}, {{ date_col }}) |>
    summarise(across(.cols = all_of(lesions), max, na.rm = TRUE)) |>
    ungroup() |>
    as_tibble()

  # deal with trim only and lame on same day: pick one representative row
  # per date (preferring a lesion-positive row over a trim-only one) for
  # all the OTHER columns
  data <- data |>
    lazy_dt() |>
    # delete footrim if lame/footrim on same day
    group_by({{ farm_col }}, {{ id_col }}, {{ date_col }}) |>
    slice_min(trimonly, n = 1, with_ties = FALSE) |>
    ungroup() |>
    as_tibble()

  # merge back to orginal data
  data <- data |>
    # remove lesion columns and get distinct rows so only 1/date event
    select(-c(all_of(lesions))) |>
    distinct({{ farm_col }}, {{ id_col }}, {{ date_col }},
      .keep_all = TRUE
    ) |>
    left_join(data_sum,
      by = join_by(
        {{ farm_col }},
        {{ id_col }}, {{ date_col }}
      )
    )
}
