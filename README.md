# 🎵 Spotify Dynamic Analytics Dashboard

Interaktywny dashboard analityczny stworzony w języku **R (Shiny)**, prezentujący wielowymiarową eksplorację cech muzycznych, popularności utworów oraz strategii artystów na podstawie bazy danych Spotify.

---

## 📊 Funkcjonalności i moduły (11 stron analizy)

Aplikacja została podzielona na 11 interaktywnych zakładek tematycznych:

1. **P1: Tonacje muzyczne** – animowane zestawienie częstotliwości występowania tonacji (*Key*) oraz ich średniej popularności (filtrowane po energii i minimalnej popularności).
2. **P2: Emocje Gatunków** – porównanie skrajnych biegunów muzycznych (najbardziej pozytywne vs najbardziej depresyjne gatunki według wskaźnika *Valence*).
3. **P3: Pojedynek Hitów** – interaktywny symulator oparty na **regresji logistycznej (`glm`)**, obliczający prawdopodobieństwo zostania *Superhitem* (`popularity > 65`) na podstawie długości utworu, taneczności i statusu *Explicit*.
4. **P4: Wpływ metrum** – analiza porównawcza popularności utworów w metrum standardowym (4/4) oraz niestandardowym (wykresy pudełkowe z wcięciem, rozkład metrum i histogramy).
5. **P5: Długość Utworów** – dynamiczna animacja zestawiająca gatunki o najdłuższych i najkrótszych utworach z uwzględnieniem statusu *Explicit*.
6. **P6: Sad Bangers** – interaktywna matryca emocji (*Plotly*) wyodrębniająca tzw. „Smutne Bangery” (wysoka taneczność przy niskiej pozytywności) oraz ranking Top 10 artystów specjalizujących się w tym nurcie.
7. **P7: Popularność & Wulgaryzmy** – rozkład gęstości popularności utworów w podziale na utwory *Clean* oraz *Explicit*.
8. **P8: Konkurencja** – zestawienie gatunków o największej oraz najmniejszej liczbie unikalnych wykonawców.
9. **P9: Iluzja Gatunków** – interaktywny wykres radarowy porównujący profile cech audio dla pokrewnych nurtów muzyki elektronicznej (*EDM* vs *Electro* vs *Electronic*).
10. **P10: Taneczność vs Akustyczność** – dynamiczny ranking gatunków o największej przewadze taneczności nad akustycznością.
11. **P11: Style Artystów** – ranking wykonawców o największej i najmniejszej zmienności stylistycznej (odchylenie standardowe energii i tempa).

---

## 🛠️ Technologie i pakiety R

* **Framework UI & Aplikacja:** `shiny`, `bslib` (motyw *Darkly*)
* **Przetwarzanie danych:** `dplyr`, `purrr`, `readr`
* **Wizualizacje statyczne i interaktywne:** `ggplot2`, `plotly`
* **Animacje:** `gganimate`, `gifski`
* **Modelowanie:** `stats::glm` (model dwumianowy)
