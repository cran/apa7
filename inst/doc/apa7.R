## -----------------------------------------------------------------------------
#| label: setup
#| include: false
library(apa7)
apa7_defaults(line_spacing = 1.5)


## -----------------------------------------------------------------------------
#| label: setup2
#| eval: false
# library(apa7)


## -----------------------------------------------------------------------------
#| label: data
d_sat <- psych::sat.act |>
  na.omit() |>
  dplyr::transmute(
    Gender = factor(gender, levels = 1:2, labels = c("Men", "Women")),
    Age = age,
    ACT,
    Verbal = SATV,
    Quantitative = SATQ
  )


## -----------------------------------------------------------------------------
#| label: first-table
fit <- lm(ACT ~ Verbal + Quantitative, data = d_sat)
apa_parameters(fit)


## -----------------------------------------------------------------------------
#| label: first-flextable
apa_parameters(fit) |>
  apa_flextable(font_size = 10, table_width = .6) 


## -----------------------------------------------------------------------------
#| label: note
apa_parameters(fit, starred = "p") |>
  apa_note()


## -----------------------------------------------------------------------------
#| label: note-flextable
apa_parameters(fit, starred = "p") |>
  apa_flextable(note = TRUE)


## -----------------------------------------------------------------------------
#| label: tour-descriptives
apa_descriptives(d_sat, by = Gender)


## -----------------------------------------------------------------------------
#| label: tour-cor
apa_cor(d_sat[, c("Age", "ACT", "Verbal", "Quantitative")])


## -----------------------------------------------------------------------------
#| label: tour-list
apa_parameters(list(
  lm(ACT ~ Verbal, data = d_sat),
  lm(ACT ~ Verbal + Quantitative, data = d_sat)
))


## -----------------------------------------------------------------------------
#| label: apa-p
apa_p(c(.0004, .0312, .5))
apa_p(.0312, inline = TRUE)


## -----------------------------------------------------------------------------
#| label: stars
p2stars(c(.0004, .0312, .5))
apa_p_star_note()


## -----------------------------------------------------------------------------
#| label: numbers
align_chr(c(2.431, -0.4, -10))
sci_md(c(123251, 0.00045, 12.3))


## -----------------------------------------------------------------------------
#| label: markdown
italic_md("M")
paste0("*R*", superscript_md("2"), subscript_md("adj"))


## -----------------------------------------------------------------------------
#| label: defaults
#| eval: false
# apa7_defaults(accuracy = .001,
#               font_family = "Arial",
#               font_size = 11,
#               line_spacing = 1,
#               intercept_text = "Intercept",
#               width_aware_padding = FALSE,
#               page_width = "a4",
#               print = "tibble",
#               citations = "keys"
#               )
# 
# # Back to the defaults
# apa7_defaults(reset = TRUE)


## -----------------------------------------------------------------------------
#| label: fontdefault
#| eval: false

# options(apa7.font_family = "Arial")


## -----------------------------------------------------------------------------
#| label: table-widths
#| eval: false
# apa_flextable(apa_parameters(fit), table_width = "page")      # 6.5 in (the default)
# apa_flextable(apa_parameters(fit), table_width = "landscape") # 9 in
# apa_flextable(apa_parameters(fit), table_width = "column")    # 3.36 in


## -----------------------------------------------------------------------------
#| label: two-column
#| eval: false
# apa7_defaults(table_width = "column")


## -----------------------------------------------------------------------------
#| label: apaquarto
#| eval: false
# install_apaquarto()
# make_apaquarto()

