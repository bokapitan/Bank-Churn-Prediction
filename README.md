# 🏦 Bank Customer Churn Prediction Tool (Capstone Project)

### An Automated Intelligence System for Customer Retention

**Authors:** Boaz, Lev, Isaac  
**Live Demo:** https://boazkapitanker.shinyapps.io/Churn_Capstone_App/  
**Technical White Paper:** [View Full Methodology](./whitepaper.pdf)

---

## 📖 Overview
Customer acquisition costs **5x more** than retention. This project is a production-ready R Shiny application designed to predict bank customer churn before it happens. 

Unlike standard "black box" models, this tool offers an **Ensemble Approach**—combining the interpretability of **Logistic Regression** with the predictive power of **Random Forests**—to provide actionable insights for bank managers.

## ✨ Key Features
* **Interactive Dashboard:** Built with `Shiny` and `bslib` for a modern, responsive UI.
* **Dual-Model Architecture:**
    * **Random Forest:** Captures complex, non-linear patterns (e.g., Age vs. Balance).
    * **Logistic Regression:** Identifies statistically significant driver variables.
    * **Ensemble Logic:** A "Union" rule to maximize sensitivity (catch every at-risk customer).
* **Leakage Prevention:** Implements a "Bait & Switch" data pipeline to strip identifiers before modeling, ensuring statistical validity.
* **SMOTE Balancing:** Automatically handles class imbalance to improve detection of rare churn events.

## 📂 Project Structure

```text
├── app.R                       # Main Shiny Application entry point
├── scripts/
│   ├── all_about_that_bank_2.R # ETL: Data cleaning, validation & type coercion
│   ├── around_the_churn.R      # ML: Partitioning, SMOTE, & Model Training
│   └── americas_next_top_model.R # Output: Evaluation metrics & Visualization logic
├── data/                       # (Optional) Folder for example datasets
└── whitepaper.pdf     # Detailed academic report & methodology