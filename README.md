# 📊 Advertising Impact on Sales using Linear Regression (R)

## 📌 Project Overview

This project analyzes how advertising expenditure across multiple channels affects product sales using **Multiple Linear Regression in R**.

The goal is to:

* Understand the relationship between advertising and sales
* Identify the most effective marketing channels
* Build a predictive model for future sales

---

## 👩‍💻 Team Members

* Nithya Albin
* Riya Mathew
* Parvathy B Nair

Department of Computer Science and Engineering
Amal Jyothi College of Engineering (Autonomous)

---

## 📂 Dataset Description

The dataset contains **200 observations** with the following variables:

| Variable  | Description                             |
| --------- | --------------------------------------- |
| TV        | Advertising budget for TV               |
| Radio     | Advertising budget for Radio            |
| Newspaper | Advertising budget for Newspaper        |
| Online    | Advertising budget for Online platforms |
| Sales     | Product sales (target variable)         |

* No missing values
* All variables are numeric

---

## ⚙️ Technologies Used

* **R Programming**
* Libraries:

  * `ggplot2`
  * `dplyr`
  * `readr`
  * `corrplot`
  * `caret`

---

## 🔍 Project Workflow

1. Data Loading
2. Exploratory Data Analysis (EDA)
3. Data Preprocessing
4. Train-Test Split (80/20)
5. Model Building (Multiple Linear Regression)
6. Model Evaluation
7. Regression Diagnostics

---

## 📈 Model Details

The regression model used:

Sales = β₀ + β₁(TV) + β₂(Radio) + β₃(Newspaper) + β₄(Online)

---

## 📊 Key Results

* **R² Score:** 0.9187
* **RMSE:** 1.7258

### 📌 Channel Effectiveness

* TV → Most influential
* Online → Strong impact
* Radio → Moderate impact
* Newspaper → Weak impact

---

## 📉 Insights

* TV advertising has the highest return on investment
* Online marketing is highly effective
* Newspaper advertising has minimal impact
* Model explains **~92% of sales variation**

---

## ⚠️ Limitations

* Assumes linear relationships
* No interaction effects considered
* External factors not included

---

## 🚀 Future Improvements

* Add interaction terms
* Use advanced models (Random Forest, Gradient Boosting)
* Build interactive dashboard (Shiny)
* Include time-series analysis

---

## ▶️ How to Run the Project

1. Open R or RStudio
2. Load dataset (`.csv`)
3. Run the R script file
4. View outputs and plots

---

## 📚 References

* *An Introduction to Statistical Learning* (James et al., 2013)
* R Documentation
* ggplot2 Documentation

---

## ⭐ Repository Structure (Suggested)

```
project/
│── data/
│     └── dataset.csv
│── scripts/
│     └── analysis.R
│── README.md
```

---

## 🙌 Acknowledgement

This project was developed as part of a **Data Analysis Mini Project using R**.
