# ==============================================================================
# indicator_registry.R — single source of truth for the Indicators tab.
#
# Each card carries:
#   ids      : the indicator_id(s) used in the SQLite metadata table (status join)
#   title    : card header text
#   paragraphs : list of paragraphs; each paragraph is a list of segments,
#                either a plain character string or a link segment produced
#                by ind_source().
#
# electoral_democracy is stored in the DB but intentionally not displayed.
# ==============================================================================

ind_source <- function(label, href) {
  list(label = label, href = href)
}

indicator_registry <- list(
  list(
    section = "A) Political System",
    cards = list(
      list(
        ids = c("fsi"),
        title = "1) International political context",
        paragraphs = list(
          list(
            "The ",
            ind_source("Fragile States Index", "https://fragilestatesindex.org/global-data/"),
            " ranges from 0 (least fragile) to 120 (most fragile). Published by the Fund for Peace."
          )
        )
      ),
      list(
        ids = c("political_stability"),
        title = "2) Domestic Political Stability",
        paragraphs = list(
          list(
            "The ",
            ind_source("Political Stability Index", "https://data360.worldbank.org/en/indicator/GOV_WGI_PV"),
            " Governance score ranges from 0 (very low stability) to 100 (very high stability)."
          )
        )
      ),
      list(
        ids = c("civil_liberties"),
        title = "3) Civic and political rights, voice and media",
        paragraphs = list(
          list(
            "The ",
            ind_source("Political Civil Liberties Index", "https://ourworldindata.org/grapher/political-civil-liberties-index"),
            " ranges from 0 (least liberties) to 1 (most liberties)."
          )
        )
      ),
      list(
        ids = c("rule_of_law"),
        title = "4) Rule of law, independence of justice, division of power",
        paragraphs = list(
          list(
            "The ",
            ind_source("Rule of Law Index", "https://ourworldindata.org/grapher/rule-of-law-index"),
            " ranges from 0 (least rule-based) to 1 (most rule-based)."
          )
        )
      )
    )
  ),
  list(
    section = "B) Development baselines",
    cards = list(
      list(
        ids = c("gdp_growth"),
        title = "1) GDP Growth",
        paragraphs = list(
          list(
            "GDP growth as published by the ",
            ind_source("World Bank", "https://data360.worldbank.org/en/indicator/WB_WDI_NY_GDP_MKTP_KD_ZG"),
            "."
          )
        )
      ),
      list(
        ids = c("income_class"),
        title = "Income classification",
        paragraphs = list(
          list(
            "Income classification based on GNI per capita (current US$), as published by the ",
            ind_source("World Bank", "https://data360.worldbank.org/en/indicator/WB_WDI_NY_GNP_PCAP_CD"),
            "."
          )
        )
      ),
      list(
        ids = c("hdi", "gender_ineq"),
        title = "2) Human capital, poverty and inequalities",
        paragraphs = list(
          list(
            "The ",
            ind_source("Human Development Index", "https://hdr.undp.org/data-center/human-development-index"),
            " is a composite statistic of life expectancy, education and per capita income, as published by the UNDP. It ranges from 0 (low human development) to 1 (high human development)."
          ),
          list(
            "The ",
            ind_source("Gender Inequality Index", "https://ourworldindata.org/grapher/gender-inequality-index-from-the-human-development-report"),
            " covers the dimensions of reproductive health, empowerment and economic status. It ranges from 0 (very low inequality) to 10 (very high inequality)."
          )
        )
      ),
      list(
        ids = c("climate_change"),
        title = "3) Climate & environment risks",
        paragraphs = list(
          list(
            "The ",
            ind_source("INFORM Climate Change", "https://drmkc.jrc.ec.europa.eu/inform-index/INFORM-Climate-Change"),
            " is essentially a future projection of the ",
            ind_source("INFORM Risk Index", "https://drmkc.jrc.ec.europa.eu/inform-index/INFORM-Risk"),
            ". It ranges from 0 (very low risk) to 10 (very high risk)."
          )
        )
      )
    )
  ),
  list(
    section = "C) Domestic partner context",
    cards = list(
      list(
        ids = c("risk_index"),
        title = "1) Operational space",
        paragraphs = list(
          list(
            "The ",
            ind_source("INFORM Risk Index", "https://drmkc.jrc.ec.europa.eu/inform-index/INFORM-Risk"),
            " is a global, open-source risk assessment for humanitarian crises and disasters. It ranges from 0 (very low risk) to 10 (very high risk)."
          )
        )
      ),
      list(
        ids = c("fog_freedom_house", "cpi"),
        title = "2) Government effectiveness and control of corruption",
        paragraphs = list(
          list(
            "The ",
            ind_source("Functioning of Government", "https://freedomhouse.org/reports/freedom-world/freedom-world-research-methodology#:~:text=C.%20FUNCTIONING%20OF%20GOVERNMENT"),
            " is one of three subcategories of Political Rights by Freedom House and ranges from 0 (worst) to 12 (best)."
          ),
          list(
            "The ",
            ind_source("Corruption Perceptions Index", "https://ourworldindata.org/grapher/ti-corruption-perception-index"),
            " ranges from 0 (most corrupt) to 100 (least corrupt)."
          )
        )
      ),
      list(
        ids = c("oda_gni"),
        title = "3) ODA as percent of recipient GNI",
        paragraphs = list(
          list(
            "Net ODA received as % of GNI, as published by the ",
            ind_source("World Bank", "https://data.worldbank.org/indicator/DT.ODA.ODAT.GN.ZS"),
            "."
          )
        )
      ),
      list(
        ids = c("ccsi", "bready_dispute_resolution"),
        title = "4) Non-state actors and private sector",
        paragraphs = list(
          list(
            "The ",
            ind_source("Civil Society Participation Index", "https://ourworldindata.org/grapher/civil-society-participation-index"),
            " ranges from 0 (least active) to 1 (most active)."
          ),
          list(
            "The ",
            ind_source("B-READY: Dispute Resolution", "https://data.worldbank.org/indicator/IC.BRE.DR.OS"),
            " measures efficiency and quality of the resolution of commercial disputes based on three dimensions (quality of regulations, public services and ease of resolving a commercial dispute). The overall score ranges from 0 (worst) to 100 (best). This is a new indicator and not yet available for all countries."
          )
        )
      )
    )
  )
)

# Flat, ordered lookup of every indicator_id shown on the Indicators tab.
indicator_registry_ids <- function() {
  unlist(lapply(indicator_registry, function(section) {
    unlist(lapply(section$cards, function(card) card$ids))
  }), use.names = FALSE)
}