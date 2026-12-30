# Group Contribution Matrix

**Course:** TPQ3783 Statistical Inference  
**Assignment:** Modular R Shiny Statistical Inference Application (StatSuite v2.0)  
**Team Name:** TEAM W  
**Submission Date:** 1 January 2027

---

## Module & Function Authorship Matrix

| Member Role | Full Name & Matric No. | Authored Files / Modules | Key Functions & Responsibilities | Contribution (%) |
| :--- | :--- | :--- | :--- | :---: |
| **Member 1** | **NUR NAJWA NAJIHAH BINTI ROSLI**<br>*(2250760)* | `R/mod_hotelling.R` | • Authored `one_sample_hotelling()` and `two_sample_hotelling()` statistical engines.<br>• Built generic dynamic UI/server (`mod_hotelling_ui()`, `mod_hotelling_server()`) supporting any uploaded dataset.<br>• Implemented helper utilities (`get_group_cols()`, `make_mu_id()`, `get_group_levels()`) for dynamic $\mu_0$ inputs and group subsetting. | 20% |
| **Member 2** | **NURUL SYAFIQA ADIELA BINTI MASRIZANI**<br>*(2250764)* | `R/mod_manova.R`<br>`R/module2_stats.R` | • Authored `mod_manova_ui()` and `mod_manova_server()` for One-Way MANOVA (Pillai, Wilks, Hotelling-Lawley, Roy) and univariate ANOVA follow-ups.<br>• Maintained v1.0 multi-variable descriptive statistics (`m2_ui`, `m2_server()`) and onboarding user guide (`m2_guide_ui`). | 20% |
| **Member 3** | **MOHAMMAD SYAHMI IMAN BIN HASNAN**<br>*(2250728)* | `R/mod_plots.R`<br>`R/module3_plots.R` | • Authored `mod_plots_ui()` and `mod_plots_server()` for interactive 2D 95% confidence ellipse visualizations.<br>• Maintained v1.0 dynamic histogram and bar chart module (`m3_ui`, `m3_server()`). | 20% |
| **Member 4** | **MOHAMAD HAZIQ IRFAN BIN MOHAMAD AMINI**<br>*(2250727)* | `R/mod_conclusions.R`<br>`R/validation_helpers.R`<br>`R/module4_tests.R` | • Authored automated plain-English conclusion generators (`hotelling_one_conclusion()`, `hotelling_two_conclusion()`, `manova_conclusions()`).<br>• Built input validation guards (`validate_alpha()` and data-check helpers).<br>• Maintained v1.0 automated one-sample & two-sample $t$/$z$-test module (`m4_ui`, `m4_server()`). | 20% |
| **Member 5** | **PUVANAN A/L JEYAKANTAN**<br>*(2250767)* | `app.R`<br>`R/mod_data.R`<br>`R/module5_regression.R`<br>`README.md` | • Architected main `app.R` integration merging v1.0 and v2.0 suites, `bslib` theme, dark/light mode, KPI value boxes, and CSV download handlers (`dl_hotelling_one`, `dl_hotelling_two`, `dl_manova_csv`).<br>• Authored `mod_data_ui()` and `mod_data_server()` for dataset upload/demo selection.<br>• Maintained v1.0 correlation & regression diagnostics (`m5_ui`, `m5_server()`), deployment setup, and `README.md`. | 20% |
| **TOTAL** | | | | **100%** |

---

## Member Declaration

Each team member listed below confirms that the contributions stated above accurately reflect their individual work on the **StatSuite v2.0** R Shiny application and that all submitted code is our group's own work.

| # | Full Name | Matric No. |
| :-: | :--- | :--- |
| 1 | NUR NAJWA NAJIHAH BINTI ROSLI | 2250760 |
| 2 | NURUL SYAFIQA ADIELA BINTI MASRIZANI | 2250764 |
| 3 | MOHAMMAD SYAHMI IMAN BIN HASNAN | 2250728 |
| 4 | MOHAMAD HAZIQ IRFAN BIN MOHAMAD AMINI | 2250727 |
| 5 | PUVANAN A/L JEYAKANTAN | 2250767 |
