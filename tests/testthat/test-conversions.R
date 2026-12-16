test_that("knots_to_mph uses the exact definition", {
  expect_equal(knots_to_mph(1), 1.150779, tolerance = 1e-6)
  expect_equal(knots_to_mph(c(0, 10)), c(0, 11.50779), tolerance = 1e-6)
  expect_true(is.na(knots_to_mph(NA)))
})

test_that("rel_humidity_pct matches Magnus (Alduchov & Eskridge)", {
  expect_equal(rel_humidity_pct(50, 50), 100)
  expect_equal(rel_humidity_pct(32, 32), 100)
  # 20 C / 10 C: es(10)/es(20) with a=17.625, b=243.04
  es <- function(t) exp(17.625 * t / (243.04 + t))
  expect_equal(rel_humidity_pct(68, 50), 100 * es(10) / es(20))
  expect_equal(round(rel_humidity_pct(68, 50), 1), 52.5)
  expect_true(is.na(rel_humidity_pct(NA, 30)))
  expect_lte(rel_humidity_pct(30, 31), 100) # rounding artefacts capped
})

test_that("wind_chill_f matches NWS table values and thresholds", {
  # NWS chart: 0 F at 15 mph -> -19 F; 30 F at 10 mph -> 21 F
  expect_equal(round(wind_chill_f(0, 15)), -19)
  expect_equal(round(wind_chill_f(30, 10)), 21)
  expect_equal(round(wind_chill_f(-20, 30)), -53)
  expect_true(is.na(wind_chill_f(50.1, 10)))
  expect_false(is.na(wind_chill_f(50, 10)))
  expect_true(is.na(wind_chill_f(20, 3)))
  expect_false(is.na(wind_chill_f(20, 3.01)))
  expect_true(is.na(wind_chill_f(NA, 10)))
  expect_true(is.na(wind_chill_f(20, NA)))
})

test_that("asos_visibility_mi day equation is Koschmieder with 0.055", {
  k <- -log(0.055)
  expect_equal(asos_visibility_mi(1, "D", "per_mi"), k)
  expect_equal(asos_visibility_mi(1, "D", "per_km"), k / 1.609344)
  expect_equal(asos_visibility_mi(0.5, "d", "per_mi"), 2 * k)
  # unknown flag -> day equation
  expect_equal(asos_visibility_mi(1, NA, "per_mi"), k)
})

test_that("asos_visibility_mi night equation solves simplified Allard", {
  s <- c(0.5, 1, 3, 10)
  v <- asos_visibility_mi(s, "N", "per_mi", cap_mi = Inf)
  expect_equal(0.084 * v, 25 * exp(-s * v), tolerance = 1e-6)
  # night visibility exceeds day visibility for the same coefficient
  expect_true(all(v > asos_visibility_mi(s, "D", "per_mi", cap_mi = Inf)))
})

test_that("asos_visibility_mi caps, handles NA and zero", {
  expect_equal(asos_visibility_mi(0.001, "D"), 10)
  expect_equal(asos_visibility_mi(0, "D"), 10)
  expect_equal(asos_visibility_mi(0, "N"), 10)
  expect_true(is.na(asos_visibility_mi(NA, "D")))
  expect_true(is.na(asos_visibility_mi(-1, "D")))
  expect_error(asos_visibility_mi(1, "D", "furlongs"))
})

test_that("asos_pressure applies the ASOS pair rule, then median", {
  r <- asos_pressure(29.00, 29.03, 29.20)
  expect_equal(r$pressure_inhg, 29.00)
  expect_equal(r$pressure_rule, "asos_pair")
  # exactly 0.04 apart counts as agreement
  r <- asos_pressure(29.10, 29.06, NA)
  expect_equal(r$pressure_inhg, 29.06)
  expect_equal(r$pressure_rule, "asos_pair")
  # lowest of the agreeing pair, not of all sensors
  r <- asos_pressure(28.50, 29.02, 29.00)
  expect_equal(r$pressure_inhg, 29.00)
  # no pair agrees -> median
  r <- asos_pressure(29.0, 29.1, 29.3)
  expect_equal(r$pressure_inhg, 29.1)
  expect_equal(r$pressure_rule, "median")
  # one sensor -> median of one
  r <- asos_pressure(NA, 29.5, NA)
  expect_equal(r$pressure_inhg, 29.5)
  expect_equal(r$pressure_rule, "median")
  r <- asos_pressure(NA, NA, NA)
  expect_true(is.na(r$pressure_inhg))
  expect_true(is.na(r$pressure_rule))
  # vectorised and recycled
  r <- asos_pressure(c(29, 30), c(29.01, 30.2))
  expect_equal(r$pressure_rule, c("asos_pair", "median"))
})

test_that("decode_ptype decodes documented and observed codes", {
  expect_equal(
    decode_ptype(c("NP", "R", "R-", "R+", "S", "S-", "S+", "P", "P ")),
    c("none", "rain", "light rain", "heavy rain", "snow", "light snow",
      "heavy snow", "precip (type unknown)", "precip (type unknown)")
  )
  expect_equal(decode_ptype(c("?1", "P?", "--", "0")), rep("unknown", 4))
  expect_true(all(is.na(decode_ptype(c("M", "M ", "", NA)))))
  expect_equal(decode_ptype("np"), "none")
})

test_that("haversine_mi is accurate", {
  expect_equal(haversine_mi(0, 0, 0, 1), 69.0934, tolerance = 1e-4)
  expect_equal(haversine_mi(40, -75, 40, -75), 0)
})

test_that("wind_field_components follow the documented sign convention", {
  # N-S field (0 deg). Wind FROM the south blows toward north: tailwind.
  w <- wind_field_components(180, 10, 0)
  expect_equal(w$wind_along_mph, 10)
  expect_equal(w$wind_cross_mph, 0, tolerance = 1e-12)
  expect_equal(w$wind_field_angle_deg, 0)
  # Wind FROM the west blows toward east = right of north: cross > 0
  w <- wind_field_components(270, 10, 0)
  expect_equal(w$wind_along_mph, 0, tolerance = 1e-12)
  expect_equal(w$wind_cross_mph, 10)
  expect_equal(w$wind_field_angle_deg, 90)
  # Wind from the north on a N-S field: headwind, angle 0
  w <- wind_field_components(0, 10, 0)
  expect_equal(w$wind_along_mph, -10)
  expect_equal(w$wind_field_angle_deg, 0)
  # Oblique: 45 deg off axis
  w <- wind_field_components(225, 10, 0)
  expect_equal(w$wind_field_angle_deg, 45)
  expect_equal(w$wind_along_mph, 10 * cos(pi / 4))
  # calm wind -> undefined angle
  expect_true(is.na(wind_field_components(0, 0, 90)$wind_field_angle_deg))
})
