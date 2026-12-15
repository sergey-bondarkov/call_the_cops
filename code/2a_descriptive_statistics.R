library(data.table)
library(gt)
library(modelsummary)
library(ggplot2)
library(forcats)
library(circhelp)

setwd(Sys.getenv("CALL_THE_COPS"))

victims_pooled <- readRDS("data/processed/victims_pooled.Rds")
victims_2024 <- readRDS("data/processed/victims_2024.Rds")

victims_pooled[victims_2024, on = "id", damage.emotional := i.damage.emotional]
victims_pooled[incident.crime_class != "Violent", 
               c("incident.offender_relationship_grouped", 
                 "incident.sexualized",
                 "incident.went_to_hospital",
                 "incident.offender_had_weapon") := NA]

weighted_mean_sem <- function(x, w) {
    if(length(x) == 0) {
        "n/a"
    } else {
        m <- weighted.mean(x, w)
        sem <- circhelp::weighted_sem(x, w)
        glue::glue("{round(m, 2)} ({round(sem, 2)})")
    }
}

# Table 1, short version for main text
datasummary(reported.police *
            (
            (`Friends or family informed` = factor(social.told_someone, c(0, 1), c("No", "Yes"))) +
            (`Medical service utilized` = factor(incident.went_to_hospital, c(0, 1), c("No", "Yes"))) +
             (Total = 1) 
            )
         ~ data.table::fdroplevels(incident.crime_class) * (N + (`Reported (SE)` = weighted_mean_sem * Arguments(w = weight))),
         output = "gt",
         fmt = 2,
         data = victims_pooled[!is.na(incident.crime_class)]) |>
    cols_hide(1) |> as_latex() |> as.character() |> cat()

# Table 1, full version for Online Supplementary

datasummary(reported.police *
            (
             (Total = 1) +
            (`Survey wave` = Factor(year)) +
            (`Friends or family informed` = factor(social.told_someone, c(0, 1), c("No", "Yes"))) +
             (`Medical service utilized` = factor(incident.went_to_hospital, c(0, 1), c("No", "Yes"))) +
             (Gender = factor(ses.male, c(0, 1), c("Female", "Male"))) +
             (Age = fct_relevel(ses.age_group, c("18-24", "25-34", "35-49", "50-64", "65+"))) +
             (`Household size` = ses.household_size_f) +
             (`Household income` = fdroplevels(ses.household_income)) +
             (`Settlement type` = ses.settlement_type) +
             (`Higher education` = factor(ses.higher_edu, c(0, 1), c("No", "Yes"))) +
             (Employment = factor(ses.employed, c(0, 1), c("No", "Yes"))) +
             (`Damage: money, thnd rub.` = damage.rub_thnd_binned) +
             (`Damage: physical` = damage.physical) +
              (`Damage: emotional (wave 2024 only)` = damage.emotional) +
              (`Incident: repeated` = factor(incident.repeated, c(0, 1), c("No", "Yes"))) +
             (`Incident: witness` = factor(incident.witness, c(0, 1), c("No", "Yes"))) +
             (`Incident: weapon` = factor(incident.offender_had_weapon, c(0, 1), c("No", "Yes"))) +
             (`Incident: victim resisted` = factor(incident.resisted, c(0, 1), c("No", "Yes"))) +
            (`Incident: sexualized` = factor(incident.sexualized, c(0, 1), c("No", "Yes"))) +
            (`Incident: self-blame` = factor(incident.self_blame, c(0, 1), c("No", "Yes"))) +
            (`Offender` = incident.offender_relationship_grouped) +
             (`Attitude: Familiar with the police` = factor(attitude.familiar_police, c(0, 1), c("No", "Yes"))) +
             (`Attitude: Has criminal record` = factor(attitude.has_crime_record, c(0, 1), c("No", "Yes")))
             )
         ~ data.table::fdroplevels(incident.crime_class) * (N + (`Reported (SE)` = weighted_mean_sem * Arguments(w = weight))),
         output = "gt",
         fmt = 2,
         data = victims_pooled[!is.na(incident.crime_class)]) |>
    cols_hide(1) |> as_latex() |> as.character() |> cat()


# Emotional impace distribution

data_2024 <- readRDS("data/raw/rcvs_rdd_2024_2026-03-14.Rds")
data_2024 <- data_2024[victims_2024, on = "ID == id", .SD]
data_2024[victims_2024, on = "ID == id", damage.emotional := i.damage.emotional]
data_2024[victims_2024, on = "ID == id", incident.crime_class := i.incident.crime_class]
ggplot(data_2024, aes(x = victim_damage_emotional, fill = damage.emotional)) +
    geom_bar(color = "black") +
    scale_x_continuous(breaks = 1:10) +
    scale_fill_grey(start = 1, end = 0) +
    facet_wrap(~incident.crime_class, scales = "free_y") +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid.minor.x = element_blank()) +
    labs(x = "How much were you emotionally affected by this situation? Please rate it on a scale from 1 to 10,\nwhere 1 is absolutely unaffected, 10 is very much affected.",
    y = "N cases",
    fill = "Recoded level of impact:")

ggsave("paper/figures/emo_imp_distrib.pdf", width = 8, height = 3)

