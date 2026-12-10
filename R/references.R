# Bibliographic references =================================================
# Single table of every reference cited in the application. It is
# used both by the in-text citations (clickable links to the online
# version of the publication) and by the "Bibliography" module, which
# lists all the references in alphabetical order. To add a reference:
# add one row here, then cite it with ref_link("<label>", "<key>").

REFERENCES <- data.frame(
  key = c(
    "bradford", "ellman", "habig", "paoletti", "noury", "arab",
    "hurlbert", "bolker", "daniels", "moe", "dunn", "nakagawa",
    "weissgerber", "szabo", "brooks", "sanchez", "catteau", "claiborne"
  ),
  text = c(
    "Bradford MM (1976) A rapid and sensitive method for the quantitation of microgram quantities of protein utilizing the principle of protein-dye binding. Analytical Biochemistry 72:248-254.",
    "Ellman GL, Courtney KD, Andres V, Featherstone RM (1961) A new and rapid colorimetric determination of acetylcholinesterase activity. Biochemical Pharmacology 7:88-95.",
    "Habig WH, Pabst MJ, Jakoby WB (1974) Glutathione S-transferases. The first enzymatic step in mercapturic acid formation. Journal of Biological Chemistry 249:7130-7139.",
    "Paoletti F, Aldinucci D, Mocali A, Caparrini A (1986) A sensitive spectrophotometric method for the determination of superoxide dismutase activity in tissue extracts. Analytical Biochemistry 154:536-541.",
    "Noury P (2016) Dosage de l'activit\u00e9 enzymatique Super Oxyde Dismutase (SOD) sur microplaque. HAL: hal-02602440.",
    "Arab K, Steghens JP (2004) Plasma lipid hydroperoxides measurement by an automated xylenol orange method. Analytical Biochemistry 325:158-163.",
    "Hurlbert SH (1984) Pseudoreplication and the design of ecological field experiments. Ecological Monographs 54:187-211.",
    "Bolker BM, Brooks ME, Clark CJ, Geange SW, Poulsen JR, Stevens MHH, White JSS (2009) Generalized linear mixed models: a practical guide for ecology and evolution. Trends in Ecology and Evolution 24:127-135.",
    "Daniels B, Gr\u00e4ff T, Kotschik P, Walter-Rohde S (2026) High time to update statistical guidance in ecotoxicology: a workshop synthesis on the revision of OECD document no. 54. Integrated Environmental Assessment and Management 22:706-716.",
    "Moe SJ, Fox DR, Wolf R (2025) Updating statistical practice in ecotoxicology: reflections and recommendations. Integrated Environmental Assessment and Management 21:475-476.",
    "Dunn PK, Smyth GK (1996) Randomized quantile residuals. Journal of Computational and Graphical Statistics 5:236-244.",
    "Nakagawa S, Johnson PCD, Schielzeth H (2017) The coefficient of determination R\u00b2 and intra-class correlation coefficient from generalized linear mixed-effects models revisited and expanded. Journal of the Royal Society Interface 14:20170213.",
    "Weissgerber TL, Milic NM, Winham SJ, Garovic VD (2015) Beyond bar and line graphs: time for a new data presentation paradigm. PLoS Biology 13:e1002128.",
    "Szab\u00f3 B, Lang Z, K\u00f6v\u00e9r S, Bakonyi G (2021) The inter-individual variance can provide additional information for the ecotoxicologists beside the mean. Ecotoxicology and Environmental Safety 217:112260.",
    "Brooks ME, Kristensen K, van Benthem KJ, Magnusson A, Berg CW, Nielsen A, Skaug HJ, M\u00e4chler M, Bolker BM (2017) glmmTMB balances speed and flexibility among packages for zero-inflated generalized linear mixed modeling. The R Journal 9:378-400.",
    "Sanchez W, Burgeot T, Porcher JM (2013) A novel \"Integrated Biomarker Response\" calculation based on reference deviation concept. Environmental Science and Pollution Research 20:2721-2725.",
    "Catteau A, Le Guernic A, Palos Ladeiro M, Dedourge-Geffard O, Bonnard M, Bonnard I, Delahaut L, Bado-Nilles A, Porcher JM, Lopes C, Geffard O, Geffard A (2023) Integrative biomarker response - Threshold (IBR-T): refinement of IBRv2 to consider the reference and threshold values of biomarkers. Journal of Environmental Management 341:118049.",
    "Claiborne A (1985) Catalase activity. In: Greenwald RA (ed) CRC Handbook of Methods for Oxygen Radical Research. CRC Press, Boca Raton, pp 283-284."
  ),
  doi = c(
    "10.1016/0003-2697(76)90527-3", "10.1016/0006-2952(61)90145-9",
    "10.1016/S0021-9258(19)42083-8", "10.1016/0003-2697(86)90026-6",
    NA, "10.1016/j.ab.2003.10.022",
    "10.2307/1942661", "10.1016/j.tree.2008.10.008", "10.1093/inteam/vjaf113",
    "10.1093/inteam/vjaf029", "10.1080/10618600.1996.10474708",
    "10.1098/rsif.2017.0213", "10.1371/journal.pbio.1002128",
    "10.1016/j.ecoenv.2021.112260", "10.32614/RJ-2017-066",
    "10.1007/s11356-012-1359-1", "10.1016/j.jenvman.2023.118049",
    "10.1201/9781351072922"
  ),
  url = c(rep(NA, 4), "https://hal.inrae.fr/hal-02602440v1", rep(NA, 13)),
  stringsAsFactors = FALSE
)

# References of the Univariate tests module.
REFERENCES <- rbind(REFERENCES, data.frame(
  key = c("shapiro", "brown_forsythe", "welch", "mann_whitney", "tukey", "kruskal", "dunn1964", "holm", "benjamini", "piepho"),
  text = c(
    "Shapiro SS, Wilk MB (1965) An analysis of variance test for normality (complete samples). Biometrika 52:591-611.",
    "Brown MB, Forsythe AB (1974) Robust tests for the equality of variances. Journal of the American Statistical Association 69:364-367.",
    "Welch BL (1947) The generalization of 'Student's' problem when several different population variances are involved. Biometrika 34:28-35.",
    "Mann HB, Whitney DR (1947) On a test of whether one of two random variables is stochastically larger than the other. Annals of Mathematical Statistics 18:50-60.",
    "Tukey JW (1949) Comparing individual means in the analysis of variance. Biometrics 5:99-114.",
    "Kruskal WH, Wallis WA (1952) Use of ranks in one-criterion variance analysis. Journal of the American Statistical Association 47:583-621.",
    "Dunn OJ (1964) Multiple comparisons using rank sums. Technometrics 6:241-252.",
    "Holm S (1979) A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics 6:65-70.",
    "Benjamini Y, Hochberg Y (1995) Controlling the false discovery rate: a practical and powerful approach to multiple testing. Journal of the Royal Statistical Society B 57:289-300.",
    "Piepho HP (2004) An algorithm for a letter-based representation of all-pairwise comparisons. Journal of Computational and Graphical Statistics 13:456-466."
  ),
  doi = c(
    "10.1093/biomet/52.3-4.591", "10.1080/01621459.1974.10482955", "10.1093/biomet/34.1-2.28",
    "10.1214/aoms/1177730491", "10.2307/3001913", "10.1080/01621459.1952.10483441",
    "10.1080/00401706.1964.10490181", NA, "10.1111/j.2517-6161.1995.tb02031.x",
    "10.1198/1061860043515"
  ),
  url = c(rep(NA, 7), "https://www.jstor.org/stable/4615733", NA, NA),
  stringsAsFactors = FALSE
))

# References of the Multivariate analyses module.
REFERENCES <- rbind(REFERENCES, data.frame(
  key = c("anderson2001", "anderson2006", "beliaeff", "broeg"),
  text = c(
    "Anderson MJ (2001) A new method for non-parametric multivariate analysis of variance. Austral Ecology 26:32-46.",
    "Anderson MJ (2006) Distance-based tests for homogeneity of multivariate dispersions. Biometrics 62:245-253.",
    "Beliaeff B, Burgeot T (2002) Integrated biomarker response: a useful tool for ecological risk assessment. Environmental Toxicology and Chemistry 21:1316-1322.",
    "Broeg K, Lehtonen KK (2006) Indices for the assessment of environmental pollution of the Baltic Sea coasts: integrated assessment of a multi-biomarker approach. Marine Pollution Bulletin 53:508-522."
  ),
  doi = c(
    "10.1111/j.1442-9993.2001.01070.pp.x", "10.1111/j.1541-0420.2005.00440.x", "10.1002/etc.5620210629",
    "10.1016/j.marpolbul.2006.02.004"
  ),
  url = rep(NA, 4),
  stringsAsFactors = FALSE
))

# References of the post-hoc tests of the Univariate tests module.
REFERENCES <- rbind(REFERENCES, data.frame(
  key = c("welch1951", "dunnett", "games_howell"),
  text = c(
    "Welch BL (1951) On the comparison of several mean values: an alternative approach. Biometrika 38:330-336.",
    "Dunnett CW (1955) A multiple comparison procedure for comparing several treatments with a control. Journal of the American Statistical Association 50:1096-1121.",
    "Games PA, Howell JF (1976) Pairwise multiple comparison procedures with unequal n's and/or variances: a Monte Carlo study. Journal of Educational Statistics 1:113-125."
  ),
  doi = c("10.1093/biomet/38.3-4.330", "10.1080/01621459.1955.10501294", "10.3102/10769986001002113"),
  url = rep(NA, 3),
  stringsAsFactors = FALSE
))

# Web address of a reference (DOI link, or URL when there is no DOI).
ref_url <- function(key) {
  i <- match(key, REFERENCES$key)
  if (is.na(i)) stop("Unknown reference key: ", key, call. = FALSE)
  if (!is.na(REFERENCES$doi[i])) paste0("https://doi.org/", REFERENCES$doi[i]) else REFERENCES$url[i]
}

# DOIs by key (used in the text of the Excel exports).
REF_DOI <- stats::setNames(REFERENCES$doi, REFERENCES$key)
STATS_DOI <- REF_DOI

# In-text citation: clickable link to the online version of the publication.
ref_link <- function(label, key) {
  tags$a(href = ref_url(key), target = "_blank", label, .noWS = "outside")
}

# In-text citation of the Statistical models module (given by DOI).
stats_cite <- function(label, doi) {
  tags$a(href = paste0("https://doi.org/", doi), target = "_blank", label, .noWS = "outside")
}

INERIS_URL <- ref_url("noury")

# Link to the microplate SOD protocol (Noury, 2016).
ineris_link <- function(label = "Noury, 2016") {
  tags$a(href = INERIS_URL, target = "_blank", label, .noWS = "outside")
}

# References in alphabetical order (Bibliography module).
bibliography_table <- function() {
  REFERENCES[order(tolower(REFERENCES$text)), , drop = FALSE]
}


## UI - Bibliography module ------------------------------------------------

bibliography_tab_ui <- function() {
  refs <- bibliography_table()
  tagList(
    h1("Bibliography"),
    p(
      "References cited in the application, in alphabetical order. Each ",
      "reference links to the online version of the publication (an ",
      "internet connection is needed to open the links)."
    ),
    tags$ul(
      class = "bibliography-list",
      lapply(seq_len(nrow(refs)), function(i) {
        link <- if (!is.na(refs$doi[i])) {
          tags$a(href = paste0("https://doi.org/", refs$doi[i]), target = "_blank", paste0("doi:", refs$doi[i]))
        } else {
          tags$a(href = refs$url[i], target = "_blank", refs$url[i])
        }
        tags$li(refs$text[i], " ", link)
      })
    ),
    h2("How to cite BEATOX"),
    p(
      span("Guinle C (", .noWS = "after"), BEATOX_YEAR, span(") BEATOX: Biochemical Endpoint Analysis ", .noWS = "before"),
      "Toolkit for Ecotoxicology. R package version ", BEATOX_VERSION, span(". ", .noWS = "before"),
      "In R, ", code("citation(\"BEATOX\")"), " gives the reference in BibTeX format."
    )
  )
}
