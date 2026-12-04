# 🎵 Spotify Dynamic Analytics Dashboard

An interactive data analytics dashboard built with **R (Shiny)**, exploring multi-dimensional audio features, track popularity drivers, and artist stylistic consistency across the Spotify catalog.

---

## 📊 Dashboard Modules (11 Analytical Views)

The application is organized into 11 interactive tabs:

1. **P1: Musical Keys (*Tonacje muzyczne*)** – Animated distribution of musical keys and their average popularity, dynamically filtered by track energy and minimum popularity threshold.
2. **P2: Genre Emotions (*Emocje Gatunków*)** – Comparative ranking of the most positive vs. most melancholic music genres based on the *Valence* metric.
3. **P3: Hit Battle (*Pojedynek Hitów*)** – Interactive simulator powered by a **logistic regression model (`glm`)** predicting the probability of a track becoming a *Superhit* (`popularity > 65`) based on duration, danceability, and explicit status.
4. **P4: Time Signature Impact (*Wpływ metrum*)** – Statistical comparison of track popularity between standard (4/4) and non-standard time signatures using notched boxplots, bar distributions, and histograms.
5. **P5: Track Duration (*Długość Utworów*)** – Dynamic animation highlighting genres with the longest and shortest average track durations, segmented by explicit content status.
6. **P6: Sad Bangers** – Interactive *Plotly* emotion matrix isolating "Sad Bangers" (high danceability paired with low valence) alongside a Top 10 ranking of artists dominating this niche.
7. **P7: Popularity & Explicit Content (*Popularność & Wulgaryzmy*)** – Kernel density estimation comparing popularity distributions between *Clean* and *Explicit* tracks across selected genres and danceability ranges.
8. **P8: Market Competition (*Konkurencja*)** – Ranking of music genres with the highest and lowest numbers of unique artists.
9. **P9: Genre Illusion (*Iluzja Gatunków*)** – Interactive radar chart comparing audio feature profiles across closely related electronic subgenres (*EDM* vs. *Electro* vs. *Electronic*).
10. **P10: Danceability vs. Acousticness (*Taneczność vs Akustyczność*)** – Animated ranking of genres with the strongest dominance of danceability over acousticness.
11. **P11: Artist Styles (*Style Artystów*)** – Ranking of artists by stylistic variability (combined standard deviation of energy and tempo), contrasting musical experimenters with consistent stylists.

---

## 🛠️ Tech Stack & R Packages

* **Web Framework & UI:** `shiny`, `bslib` (*Darkly* Bootstrap 5 theme)
* **Data Wrangling:** `dplyr`, `purrr`, `readr`
* **Static & Interactive Visualization:** `ggplot2`, `plotly`
* **Animations:** `gganimate`, `gifski`
* **Statistical Modeling:** `stats::glm` (binomial logistic regression)
