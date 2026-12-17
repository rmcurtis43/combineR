test_that("bundled combine data covers 2000 to 2026 with no duplicate rows", {
  expect_equal(min(combine_all$combine_year), 2000)
  expect_gte(max(combine_all$combine_year), 2026)
  expect_equal(anyDuplicated(combine_all), 0)
  expect_setequal(unique(combine_all$position2),
                  c("DB", "DL", "LB", "LS", "OL", "PK", "QB", "RB", "TE", "WR"))
})

test_that("bundled draft data covers 1936 to 2026 with no duplicate rows", {
  expect_equal(min(draft_all$draft_year), 1936)
  expect_gte(max(draft_all$draft_year), 2026)
  expect_equal(anyDuplicated(draft_all), 0)
  # every draft from 1980 on has a first overall pick
  firsts <- draft_all$draft_year[draft_all$draft_overall_pick == 1 & draft_all$draft_year >= 1980]
  expect_true(all(1980:2026 %in% firsts))
})

test_that("known combine results are correct", {
  chase <- combine_all[combine_all$player == "Ja'Marr Chase" & combine_all$combine_year == 2021, ]
  expect_equal(nrow(chase), 1)
  expect_equal(chase$draft_overall_pick, 5)
  expect_equal(chase$draft_team, "Cincinnati Bengals")

  mendoza <- combine_all[combine_all$player == "Fernando Mendoza" & combine_all$combine_year == 2026, ]
  expect_equal(nrow(mendoza), 1)
  expect_equal(mendoza$draft_overall_pick, 1)
  expect_equal(mendoza$draft_team, "Las Vegas Raiders")
})

test_that("jump power estimates follow the Sayers and Mann equations", {
  d <- combine_all[!is.na(combine_all$vertical_cm) & !is.na(combine_all$broad_jump_cm), ][1, ]
  expect_equal(d$vertical_jump_power_w, 60.7 * d$vertical_cm + 45.3 * d$weight_kg - 2055)
  expect_equal(d$broad_jump_power_w, 32.49 * d$broad_jump_cm + 39.69 * d$weight_kg - 7608)
})
