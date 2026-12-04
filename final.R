library(shiny)
library(ggplot2)
library(gganimate)
library(gifski)
library(dplyr)
library(bslib)
library(purrr)
library(readr)
library(plotly)

# ==============================================================================
# 1. WCZYTANIE I POŁĄCZENIE DANYCH
# ==============================================================================
file_paths <- list.files(path = "data", pattern = "\\.csv$", full.names = TRUE)
spotify_raw <- map_dfr(file_paths, read_csv, show_col_types = FALSE)
df <- spotify_raw

# Wstępne przygotowanie typów danych
df$explicit <- as.character(df$explicit)
df$time_signature <- as.factor(df$time_signature)

# Dodanie kolumny pomocniczej duration_min do przygotowania modelu regresji
df <- df %>% mutate(duration_min = duration_ms / 60000)

# Wyciągnięcie najpopularniejszych gatunków do filtrów UI
top_genres <- df %>% 
  count(track_genre, sort = TRUE) %>% 
  head(20) %>% 
  pull(track_genre)

# ==============================================================================
# 2. TRENOWANIE MODELU
# ==============================================================================
df <- df %>% 
  mutate(
    is_superhit = ifelse(popularity > 65, 1, 0),
    explicit = toupper(as.character(explicit))
  )

model <- glm(is_superhit ~ duration_min + danceability + explicit, 
             data = df, 
             family = binomial)

# ==============================================================================
# 3. INTERFEJS UŻYTKOWNIKA (UI) - POPRAWIONA KOLEJNOŚĆ I NUMERACJA STRON
# ==============================================================================
ui <- page_navbar(
  title = "Spotify Dynamic Analytics Dashboard",
  theme = bs_theme(
    version = 5,
    bootswatch = "darkly", 
    primary = "#1DB954"
  ),
  
  # STRONA 1 (dawna P3)
  nav_panel(
    title = "P1: Tonacje muzyczne",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P1",
        sliderInput("p3_energy", "Zakres energii utworów:", min = 0, max = 1, value = c(0.2, 0.8), step = 0.05),
        sliderInput("p3_min_pop", "Minimalna popularność utworu:", min = 0, max = 100, value = 20)
      ),
      card(
        card_header("Sekwencyjne zestawienie częstotliwości tonacji i ich popularności"),
        imageOutput("anim_p3", height = "500px")
      )
    )
  ),
  
  # STRONA 2 (dawna P7)
  nav_panel(
    title = "P2: Emocje Gatunków",
    layout_sidebar(
      sidebar = sidebar(
        title = "Konfiguracja P2",
        sliderInput("p7_ile_gatunkow", "Liczba gatunkow na kazdym biegunie:", min = 2, max = 15, value = 5, step = 1)
      ),
      card(
        card_header("Najbardziej pozytywne i depresyjne gatunki muzyczne"),
        plotOutput("plot_p7_valence", height = "500px")
      )
    )
  ),
  
  # STRONA 3 (dawna P6)
  nav_panel(
    title = "P3: Pojedynek Hitów",
    h2("Pojedynek: Klasyk vs TikTok Hit", class = "text-center my-4"),
    layout_columns(
      card(
        card_header("🔴 Utwór A (Stara Szkoła)"),
        sliderInput("durA", "Długość (min):", 1, 8, 5, 0.5),
        sliderInput("danceA", "Taneczność (0-1):", 0, 1, 0.4, 0.1),
        checkboxInput("expA", "Wulgaryzmy (Explicit)", FALSE)
      ),
      card(
        card_header("🟢 Utwór B (Nowa Fala)"),
        sliderInput("durB", "Długość (min):", 1, 8, 2.5, 0.5),
        sliderInput("danceB", "Taneczność (0-1):", 0, 1, 0.9, 0.1),
        checkboxInput("expB", "Wulgaryzmy (Explicit)", TRUE)
      )
    ),
    card(
      card_header("Szansa na zostanie SUPERHITEM (Popularność > 65)"),
      plotOutput("battlePlot", height = "300px")
    )
  ),
  
  # STRONA 4 (dawna P4)
  nav_panel(
    title = "P4: Wpływ metrum",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P4",
        sliderInput("p4_tempo", "Zakres tempa (BPM):", min = 40, max = 220, value = c(80, 160)),
        selectInput("p4_genre", "Wybrany gatunek:", choices = c("Wszystkie", top_genres), selected = "Wszystkie")
      ),
      layout_columns(
        col_widths = c(12, 6, 6),
        card(
          card_header("Rozkład popularności (Notch Boxplot) według typu metrum"),
          plotOutput("plot_p4_boxplot", height = "400px")
        ),
        card(
          card_header("Ogólny rozkład metrum muzycznego w wybranym zakresie"),
          plotOutput("plot_q4_dist", height = "350px")
        ),
        card(
          card_header("Histogram rozkładu popularności wg. Metrum"),
          plotOutput("plot_q4_hist", height = "350px")
        )
      )
    )
  ),
  
  # STRONA 5 (dawna P8)
  nav_panel(
    title = "P5: Długość Utworów",
    layout_sidebar(
      sidebar = sidebar(
        title = "Konfiguracja P5",
        sliderInput("p8_ile_gatunkow", "Liczba gatunkow na kazdym biegunie:", min = 2, max = 15, value = 10, step = 1),
        checkboxGroupInput("p8_explicit", "Status explicit:", choices = c("TRUE", "FALSE"), selected = c("TRUE", "FALSE"), inline = TRUE)
      ),
      card(
        card_header("Top najdłuższych i najkrótszych gatunków muzycznych"),
        imageOutput("anim_p8_duration", height = "550px")
      )
    )
  ),
  
  # STRONA 6 (dawna P10)
  nav_panel(
    title = "P6: Sad Bangers",
    layout_sidebar(
      sidebar = sidebar(
        title = "Matryca emocji",
        sliderInput("p10_n_songs", "Liczba najpopularniejszych utworów do analizy:", min = 500, max = 5000, value = 2500, step = 500),
        p("Smutne Bangery to piosenki o wysokiej taneczności, ale niskiej pozytywności (valence).")
      ),
      layout_columns(
        col_widths = c(12, 12),
        card(
          card_header("Matryca Emocji i zjawisko 'Sad Bangers' (Plotly)"),
          plotlyOutput("plot_p10_matryca", height = "500px")
        ),
        card(
          card_header("Królowie Melancholijnego Parkietu (Top 10 Autorów)"),
          plotlyOutput("plot_p10_krolowie", height = "450px")
        )
      )
    )
  ),
  
  # STRONA 7 (dawna P1)
  nav_panel(
    title = "P7: Popularność & Wulgaryzmy",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P7",
        sliderInput("p1_dance", "Zakres taneczności (Danceability):", min = 0, max = 1, value = c(0, 1), step = 0.05),
        selectInput("p1_genre", "Wybrany gatunek:", choices = c("Wszystkie", top_genres), selected = "Wszystkie")
      ),
      card(
        card_header("Rozkład gęstości popularności utworów (Clean vs Explicit)"),
        plotOutput("plot_p1_density", height = "500px")
      )
    )
  ),
  
  # STRONA 8 (dawna P9)
  nav_panel(
    title = "P8: Konkurencja",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P8",
        radioButtons("wybor_skrajnosci", "Pokaż gatunki, które mają:",
                     choices = c("Najwięcej autorów" = "top", "Najmniej autorów" = "bottom")),
        sliderInput("ile_gatunkow", "Liczba gatunków:", min = 3, max = 12, value = 6, step = 1)
      ),
      card(
        card_header("Konkurencja w świecie muzyki (Liczba unikalnych artystów)"),
        plotOutput("wykres_konkurencji", height = "500px")
      )
    )
  ),
  
  # STRONA 9 (dawna P11)
  nav_panel(
    title = "P9: Iluzja Gatunków",
    layout_sidebar(
      sidebar = sidebar(
        title = "Analiza marketingowa",
        p("Wykres radarowy porównuje profile muzyczne trzech pokrewnych gatunków muzyki elektronicznej.")
      ),
      card(
        card_header("Profil cech audio: EDM vs Electro vs Electronic"),
        plotlyOutput("plot_p11_radar", height = "550px")
      )
    )
  ),
  
  # STRONA 10 (dawna P2)
  nav_panel(
    title = "P10: Taneczność vs Akustyczność",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P10",
        checkboxGroupInput("p2_explicit", "Status utworu (Explicit):", choices = unique(df$explicit), selected = unique(df$explicit), inline = TRUE)
      ),
      card(
        card_header("Dynamiczny ranking: Top 5 vs Bottom 5 gatunków muzycznych"),
        imageOutput("anim_p2", height = "500px")
      )
    )
  ),
  
  # STRONA 11 (dawna P5)
  nav_panel(
    title = "P11: Style Artystów",
    layout_sidebar(
      sidebar = sidebar(
        title = "Zakres badania P11",
        numericInput("p5_min_tracks", "Minimalna liczba utworów artysty w bazie:", value = 25, min = 5, max = 150),
        sliderInput("p5_pop", "Zakres popularności utworów artysty:", min = 0, max = 100, value = c(0, 100))
      ),
      card(
        card_header("Ranking zmienności: Eksperymentatorzy vs Konserwatyści"),
        imageOutput("anim_p5", height = "500px")
      )
    )
  )
)

# ==============================================================================
# 4. LOGIKA SERWERA
# ==============================================================================
server <- function(input, output, session) {
  
  # STRONA P7 (dawna P1): ROZKŁAD GĘSTOŚCI
  output$plot_p1_density <- renderPlot({
    data_filtered <- df %>% filter(danceability >= input$p1_dance[1], danceability <= input$p1_dance[2])
    if (input$p1_genre != "Wszystkie") data_filtered <- data_filtered %>% filter(track_genre == input$p1_genre)
    
    ggplot(data_filtered, aes(x = popularity, fill = explicit, color = explicit)) +
      geom_density(alpha = 0.4, linewidth = 0.8) +
      labs(x = "Popularność utworu (0-100)", y = "Gęstość występowania", fill = "Status Explicit", color = "Status Explicit") +
      scale_fill_manual(values = c("FALSE" = "#1DB954", "TRUE" = "#E91429")) +
      scale_color_manual(values = c("FALSE" = "#1DB954", "TRUE" = "#E91429")) +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222", size = 13),
        axis.text = element_text(color = "#222222"),
        axis.title = element_text(face = "bold", color = "#222222"),
        panel.grid.major = element_line(color = "#e0e0e0"),
        panel.grid.minor = element_line(color = "#f0f0f0"),
        legend.text = element_text(color = "#222222"),
        legend.title = element_text(face = "bold", color = "#222222"),
        legend.position = "bottom"
      )
  })
  
  # STRONA P10 (dawna P2): ANIMACJA
  output$anim_p2 <- renderImage({
    data_filtered <- df %>% filter(explicit %in% input$p2_explicit)
    
    df_q2_topbot <- data_filtered %>%
      group_by(track_genre) %>%
      summarise(avg_dance = mean(danceability, na.rm = TRUE), avg_acoustic = mean(acousticness, na.rm = TRUE), .groups = "drop") %>%
      mutate(wskaźnik = avg_dance - avg_acoustic) %>% arrange(desc(wskaźnik))
    
    top_5_dance <- slice_head(df_q2_topbot, n = 5) %>% mutate(kategoria = "Top 5 (Taneczne)")
    bot_5_acoustic <- slice_tail(df_q2_topbot, n = 5) %>% mutate(kategoria = "Bottom 5 (Akustyczne)")
    plot_data_q2 <- bind_rows(top_5_dance, bot_5_acoustic)
    
    p <- ggplot(plot_data_q2, aes(x = reorder(track_genre, wskaźnik), y = wskaźnik, fill = kategoria)) +
      geom_col(color = "black") + coord_flip() + 
      labs(title = "Przewaga taneczności nad akustycznością", subtitle = "Dodawanie: {closest_state}", x = "Gatunek", y = "Wskaźnik") +
      scale_fill_manual(values = c("Top 5 (Taneczne)" = "springgreen4", "Bottom 5 (Akustyczne)" = "sienna")) +
      theme_minimal() + transition_states(reorder(track_genre, wskaźnik), transition_length = 1, state_length = 1) + shadow_mark()
    
    img_path <- animate(p, renderer = gifski_renderer(), nframes = 20, width = 650, height = 450, res = 90)
    list(src = img_path, contentType = 'image/gif')
  }, deleteFile = TRUE)
  
  # STRONA P1 (dawna P3): ANIMACJA
  output$anim_p3 <- renderImage({
    data_filtered <- df %>% filter(energy >= input$p3_energy[1], energy <= input$p3_energy[2], popularity >= input$p3_min_pop)
    df_key <- data_filtered %>% group_by(key) %>% summarise(count = n(), avg_popularity = mean(popularity, na.rm = TRUE), .groups = "drop") %>% mutate(key = as.factor(key))
    
    stan_koncowy <- df_key %>% mutate(wartosc_animowana = count, etap = "koniec")
    stan_zero <- df_key %>% mutate(wartosc_animowana = 0, etap = " start ")
    df_anim <- bind_rows(stan_zero, stan_koncowy)
    
    p <- ggplot(df_anim, aes(x = key, y = wartosc_animowana, fill = avg_popularity)) +
      geom_col(color = "black", width = 0.7) + scale_fill_gradient(low = "lightblue", high = "darkblue") +
      labs(title = "Częstotliwość tonacji i ich popularność", x = "Tonacja (Key)", y = "Liczba utworów", fill = "Śr. Popularność") +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222"),
        plot.background = element_rect(fill = "white", color = NA)
      ) +
      transition_states(etap, transition_length = 3, state_length = 3) +
      ease_aes('sine-in-out')
    
    img_path <- animate(p, renderer = gifski_renderer(), nframes = 30, fps = 10, width = 650, height = 450, res = 90)
    list(src = img_path, contentType = 'image/gif')
  }, deleteFile = TRUE)
  
  # REAKTYWNY ZBIÓR DLA STRONY P4
  p4_filtered_df <- reactive({
    data_filtered <- df %>% filter(tempo >= input$p4_tempo[1], tempo <= input$p4_tempo[2])
    if (input$p4_genre != "Wszystkie") data_filtered <- data_filtered %>% filter(track_genre == input$p4_genre)
    data_filtered %>% mutate(kategoria_metrum = ifelse(time_signature == 4, "Standardowe (4/4)", "Niestandardowe"))
  })
  
  # STRONA P4: BOXPLOT
  output$plot_p4_boxplot <- renderPlot({
    ggplot(p4_filtered_df(), aes(x = kategoria_metrum, y = popularity, fill = kategoria_metrum)) +
      geom_boxplot(notch = TRUE, color = "black", alpha = 0.8) +
      labs(x = "Kategoria metrum muzycznego", y = "Popularność utworów (0-100)", fill = "Typ metrum") +
      scale_fill_manual(values = c("Standardowe (4/4)" = "#1DB954", "Niestandardowe" = "#E91429")) +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222", size = 13),
        axis.text = element_text(color = "#222222"),
        axis.title = element_text(face = "bold", color = "#222222"),
        panel.grid.major = element_line(color = "#e0e0e0"),
        panel.grid.minor = element_line(color = "#f0f0f0"),
        legend.text = element_text(color = "#222222"),
        legend.title = element_text(face = "bold", color = "#222222"),
        legend.position = "bottom"
      )
  })
  
  # STRONA P4: ROZKŁAD BAR
  output$plot_q4_dist <- renderPlot({
    ggplot(p4_filtered_df(), aes(x = time_signature)) +
      geom_bar(fill = "#1DB954", color = "black") +
      geom_text(stat = 'count', aes(label = after_stat(count)), vjust = -0.5, color = "#222222", fontface = "bold") +
      labs(x = "Wartość metrum (Time Signature)", y = "Liczba utworów") +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222", size = 12),
        axis.text = element_text(color = "#222222"),
        axis.title = element_text(face = "bold", color = "#222222"),
        panel.grid.major = element_line(color = "#e0e0e0")
      )
  })
  
  # STRONA P4: HISTOGRAM
  output$plot_q4_hist <- renderPlot({
    ggplot(p4_filtered_df(), aes(x = popularity, fill = kategoria_metrum)) +
      geom_histogram(position = "dodge", bins = 30, alpha = 0.8, color = "black") +
      labs(x = "Popularność", y = "Częstość", fill = "Metrum") +
      scale_fill_manual(values = c("Standardowe (4/4)" = "steelblue", "Niestandardowe" = "darkorange")) +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222", size = 12),
        axis.text = element_text(color = "#222222"),
        axis.title = element_text(face = "bold", color = "#222222"),
        panel.grid.major = element_line(color = "#e0e0e0"),
        legend.text = element_text(color = "#222222"),
        legend.position = "bottom"
      )
  })
  
  # STRONA P11 (dawna P5): ANIMACJA
  output$anim_p5 <- renderImage({
    data_filtered <- df %>% filter(popularity >= input$p5_pop[1], popularity <= input$p5_pop[2])
    top_artists <- data_filtered %>% group_by(artists) %>% summarise(count = n(), .groups = "drop") %>% filter(count >= input$p5_min_tracks) %>% pull(artists)
    
    df_q5 <- data_filtered %>%
      filter(artists %in% top_artists) %>% group_by(artists) %>%
      summarise(sd_energy = sd(energy, na.rm = TRUE), sd_tempo = sd(tempo, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(sd_energy), !is.na(sd_tempo)) %>%
      mutate(var_score = as.vector(scale(sd_energy) + scale(sd_tempo))) %>% arrange(desc(var_score))
    
    top_5_exp <- slice_head(df_q5, n = 5) %>% mutate(typ = "Eksperymentatorzy")
    top_5_con <- slice_tail(df_q5, n = 5) %>% mutate(typ = "Konserwatyści")
    df_q5_plot <- bind_rows(top_5_exp, top_5_con)
    
    p <- ggplot(df_q5_plot, aes(x = reorder(artists, var_score), y = var_score, fill = typ)) +
      geom_col(color = "black") + coord_flip() +
      labs(title = "Top-5 Eksperymentatorów & Konserwatystów", subtitle = "Profil twórczości: {closest_state}", x = "Artysta", y = "Wskaźnik zmienności") +
      theme_minimal() + transition_states(reorder(artists, var_score), transition_length = 1, state_length = 1) + shadow_mark()
    
    img_path <- animate(p, renderer = gifski_renderer(), nframes = 20, width = 650, height = 450, res = 90)
    list(src = img_path, contentType = 'image/gif')
  }, deleteFile = TRUE)
  
  # STRONA P3 (dawna P6): LOGIKA DLA BATTLEPLOT
  output$battlePlot <- renderPlot({
    valA_str <- ifelse(input$expA, "TRUE", "FALSE")
    valB_str <- ifelse(input$expB, "TRUE", "FALSE")
    
    newdataA <- data.frame(duration_min = input$durA, danceability = input$danceA, explicit = valA_str, stringsAsFactors = FALSE)
    newdataB <- data.frame(duration_min = input$durB, danceability = input$danceB, explicit = valB_str, stringsAsFactors = FALSE)
    
    probA <- predict(model, newdata = newdataA, type = "response")
    probB <- predict(model, newdata = newdataB, type = "response")
    
    szansaA <- as.numeric(probA) * 100
    szansaB <- as.numeric(probB) * 100
    
    df_battle <- data.frame(Utwor = c("Utwór A", "Utwór B"), Szansa = c(szansaA, szansaB), Kolor = c("#E91429", "#1DB954"))
    
    ggplot(df_battle, aes(x = Utwor, y = Szansa, fill = Kolor)) +
      geom_col(width = 0.5) + scale_fill_identity() +
      geom_text(aes(label = paste0(round(Szansa, 1), "%")), vjust = -0.5, color = "#222222", size = 8, fontface = "bold") +
      ylim(0, max(max(szansaA, szansaB) + 15, 50)) + theme_void() +
      theme(
        axis.text.x = element_text(color = "#222222", size = 18, face = "bold"),
        plot.background = element_rect(fill = "white", color = NA)
      )
  }, bg = "white")
  
  # STRONA P2 (dawna P7): WYKRES EMOCJI GATUNKÓW
  output$plot_p7_valence <- renderPlot({
    df_q6 <- df %>%
      group_by(track_genre) %>%
      summarise(avg_valence = mean(valence, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_valence))
    
    validate(need(nrow(df_q6) >= (input$p7_ile_gatunkow * 2), "Zbyt mało unikalnych gatunków w bazie danych dla wybranej wartości."))
    
    top_pos <- slice_head(df_q6, n = input$p7_ile_gatunkow) %>% mutate(nastroj = "Pozytywne")
    top_neg <- slice_tail(df_q6, n = input$p7_ile_gatunkow) %>% mutate(nastroj = "Depresyjne")
    df_q6_plot <- bind_rows(top_pos, top_neg)
    
    ggplot(df_q6_plot, aes(x = reorder(track_genre, avg_valence), y = avg_valence, fill = nastroj)) +
      geom_col(width = 0.75, color = "black") + coord_flip() +      
      geom_text(aes(label = round(avg_valence, 3)), hjust = -0.3, fontface = "bold", size = 4.5, color = "#222222") +
      scale_fill_manual(values = c("Pozytywne" = "orange", "Depresyjne" = "gray")) + 
      scale_y_continuous(limits = c(0, max(df_q6_plot$avg_valence) * 1.25)) +
      labs(title = paste("Najbardziej pozytywne i depresyjne gatunki muzyczne (Bieguny po:", input$p7_ile_gatunkow, ")"), 
           x = "Gatunek muzyczny", y = "Wskaźnik pozytywności (Valence)", fill = "Nastrój") +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", size = 15, color = "#222222"),
        axis.title.x = element_text(face = "bold", color = "#222222", size = 12),
        axis.title.y = element_text(face = "bold", color = "#222222", size = 12),
        axis.text.y = element_text(face = "bold", color = "#222222", size = 11),
        axis.text.x = element_text(color = "#222222"),
        legend.text = element_text(color = "#222222", size = 11),
        legend.title = element_text(face = "bold", color = "#222222"),
        text = element_text(color = "#222222"),
        plot.background = element_rect(fill = "white", color = NA)
      )
  }, bg = "white")
  
  # STRONA P5 (dawna P8): ANIMACJA DŁUGOŚCI UTWORÓW
  output$anim_p8_duration <- renderImage({
    df_filtered <- df %>%
      filter(toupper(as.character(explicit)) %in% toupper(input$p8_explicit))
    
    df_q7 <- df_filtered %>%
      group_by(track_genre) %>%
      summarise(avg_duration_sec = mean(duration_ms, na.rm = TRUE) / 1000, .groups = "drop") %>%
      arrange(desc(avg_duration_sec))
    
    if (nrow(df_q7) < (input$p8_ile_gatunkow * 2)) {
      p_empty <- ggplot() + labs(title = "Zbyt mało danych dla filtrów") + theme_void()
      img_path <- animate(p_empty, nframes = 2, renderer = gifski_renderer())
      return(list(src = img_path, contentType = 'image/gif'))
    }
    
    top_long <- slice_head(df_q7, n = input$p8_ile_gatunkow) %>% mutate(kategoria = "Najdłuższe")
    top_short <- slice_tail(df_q7, n = input$p8_ile_gatunkow) %>% mutate(kategoria = "Najkrótsze")
    df_q7_plot <- bind_rows(top_long, top_short)
    
    stan_koncowy <- df_q7_plot %>% mutate(wartosc_animowana = avg_duration_sec, etap = "koniec")
    stan_zero <- df_q7_plot %>% mutate(wartosc_animowana = 0, etap = " start ")        
    df_q7_anim <- bind_rows(stan_zero, stan_koncowy)
    
    p7 <- ggplot(df_q7_anim, aes(x = reorder(track_genre, avg_duration_sec), y = wartosc_animowana, fill = kategoria)) +
      geom_col(width = 0.7, color = "black") + coord_flip() +
      scale_fill_manual(values = c("Najdłuższe" = "darkblue", "Najkrótsze" = "lightblue")) +
      labs(title = paste("Najdłuższe i najkrótsze gatunki muzyczne (Bieguny po:", input$p8_ile_gatunkow, ")"), 
           x = "Gatunek", y = "Średnia długość (sekundy)", fill = "Kategoria") +
      geom_text(aes(label = round(avg_duration_sec, 0)), hjust = -0.3, fontface = "oblique", size = 4, color = '#222222') +
      scale_y_continuous(limits = c(0, max(df_q7_plot$avg_duration_sec) * 1.25)) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", size = 14, color = "#222222"),
        axis.title.x = element_text(face = "bold", color = "#222222"),
        axis.title.y = element_text(face = "bold", color = "#222222"),
        axis.text.y = element_text(face = "bold", color = "#222222"),
        axis.text.x = element_text(color = "#222222"),
        legend.text = element_text(color = "#222222"),
        legend.title = element_text(face = "bold", color = "#222222"),
        legend.position = "top",
        text = element_text(color = "#222222"),
        plot.background = element_rect(fill = "white", color = NA)
      ) +
      transition_states(etap, transition_length = 3, state_length = 3) +
      ease_aes('sine-in-out')
    
    img_path <- animate(p7, nframes = 60, fps = 12, width = 650, height = 500, renderer = gifski_renderer())
    list(src = img_path, contentType = 'image/gif')
  }, deleteFile = TRUE)
  
  # STRONA P8 (dawna P9): WYKRES GĘSTOŚCI KONKURENCJI
  output$wykres_konkurencji <- renderPlot({
    df_konkurencja <- df %>%
      group_by(track_genre) %>%
      summarise(liczba_artystow = n_distinct(artists, na.rm = TRUE), .groups = "drop")
    
    if (input$wybor_skrajnosci == "top") {
      df_plot <- df_konkurencja %>% arrange(desc(liczba_artystow)) %>% head(input$ile_gatunkow)
      kolory_gradientu <- c("violet", "lightgreen")
      tytul_dynamiczny <- paste("TOP", input$ile_gatunkow, "- Gatunki z największą konkurencją")
    } else {
      df_plot <- df_konkurencja %>% arrange(liczba_artystow) %>% head(input$ile_gatunkow)
      kolory_gradientu <- c("#B71C1C", "#FFD600")
      tytul_dynamiczny <- paste("TOP", input$ile_gatunkow, "- Gatunki z najmniejszą konkurencją")
    }
    
    ggplot(df_plot, aes(x = reorder(track_genre, liczba_artystow), y = liczba_artystow, fill = liczba_artystow)) +
      geom_col(width = 0.65, show.legend = FALSE, color = "white", size = 0.3) + coord_flip() + 
      geom_text(aes(label = paste(liczba_artystow, "twórców")), hjust = -0.15, size = 5.5, fontface = "bold", color = "white") +
      scale_fill_gradient(low = kolory_gradientu[1], high = kolory_gradientu[2]) +
      scale_y_continuous(limits = c(0, max(df_plot$liczba_artystow) * 1.35)) +
      labs(title = tytul_dynamiczny, x = NULL, y = NULL) +
      theme_minimal(base_size = 15) +
      theme(
        plot.title = element_text(face = "bold", size = 18, color = "forestgreen"),
        axis.text.y = element_text(face = "bold", color = "white", size = 13),
        axis.text.x = element_blank(), 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "#212121", color = NA), 
        panel.background = element_rect(fill = "#212121", color = NA)
      )
  })
  
  # STRONA P6 (dawna P10): INTERAKTYWNA MATRYCA EMOCJI
  output$plot_p10_matryca <- renderPlotly({
    dane_emocje <- df %>%
      slice_max(order_by = popularity, n = input$p10_n_songs, with_ties = FALSE) %>%
      mutate(
        Kwadrant = case_when(
          valence <= 0.4 & danceability >= 0.7 ~ "1. Smutne Bangery",
          valence > 0.6 & danceability >= 0.7 ~ "2. Szczęśliwe hity",
          valence <= 0.4 & danceability <= 0.5 ~ "3. Depresyjne i wolne",
          TRUE ~ "4. Reszta utworów"
        )
      )
    
    wykres_nastroje <- ggplot(dane_emocje, aes(
      x = valence, y = danceability, color = Kwadrant, 
      text = paste("Utwór:", track_name, "<br>Artysta:", artists, "<br>Pop.:", popularity)
    )) +
      geom_point(alpha = 0.5, size = 1.8) +
      scale_color_manual(values = c(
        "1. Smutne Bangery" = "#9b59b6", "2. Szczęśliwe hity" = "#f1c40f",
        "3. Depresyjne i wolne" = "#34495e", "4. Reszta utworów" = "#bdc3c7"
      )) +
      geom_vline(xintercept = 0.5, linetype = "dashed", color = "black", alpha = 0.3) +
      geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", alpha = 0.3) +
      labs(title = "Matryca Emocji (Wydzielone Sad Bangers)", x = "Pozytywność utworu (Valence)", y = "Taneczność (Danceability)", color = "Kwadrant") +
      theme_minimal() + 
      theme(
        text = element_text(color = "#222222"),
        axis.title.x = element_text(face = "bold", color = "#222222"),
        axis.title.y = element_text(face = "bold", color = "#222222"),
        axis.text = element_text(color = "#222222"),
        panel.grid.major = element_line(color = "#e0e0e0")
      )
    
    ggplotly(wykres_nastroje, tooltip = "text") %>% 
      layout(
        plot_bgcolor = "white",
        paper_bgcolor = "white",
        legend = list(font = list(color = "#222222")),
        xaxis = list(title = list(font = list(color = "#222222")), tickfont = list(color = "#222222")),
        yaxis = list(title = list(font = list(color = "#222222")), tickfont = list(color = "#222222"))
      )
  })
  
  # STRONA P6 (dawna P10): KRÓLOWIE MELANCHOLII
  output$plot_p10_krolowie <- renderPlotly({
    top_smutni_artysci <- df %>%
      filter(valence <= 0.4, danceability >= 0.7) %>%
      group_by(artists) %>%
      summarise(
        Liczba_Smutnych_Bangerow = n(),
        Srednia_Popularnosc = round(mean(popularity, na.rm = TRUE), 1),
        .groups = "drop"
      ) %>%
      filter(Srednia_Popularnosc > 40) %>%
      arrange(desc(Liczba_Smutnych_Bangerow)) %>% head(10)
    
    wykres_krolowie <- ggplot(top_smutni_artysci, aes(
      x = reorder(artists, Liczba_Smutnych_Bangerow), y = Liczba_Smutnych_Bangerow,
      fill = Srednia_Popularnosc,
      text = paste("<b>", artists, "</b><br>Liczba Smutnych Bangerów:", Liczba_Smutnych_Bangerow, "<br>Średnia popularność:", Srednia_Popularnosc)
    )) +
      geom_col(color = "white", linewidth = 0.3, alpha = 0.9) + coord_flip() + 
      scale_fill_gradient(low = "#b2bec3", high = "#8e44ad", name = "Średnia Pop.") +
      labs(title = "Królowie Melancholijnego Parkietu (Top 10)", x = "Wykonawca", y = "Liczba wyprodukowanych utworów") +
      theme_minimal() +
      theme(
        text = element_text(color = "#222222"),
        axis.title.x = element_text(face = "bold", color = "#222222"),
        axis.title.y = element_text(face = "bold", color = "#222222"),
        axis.text.y = element_text(face = "bold", color = "#222222"),
        axis.text.x = element_text(color = "#222222")
      )
    
    ggplotly(wykres_krolowie, tooltip = "text") %>% 
      layout(
        plot_bgcolor = "white",
        paper_bgcolor = "white",
        xaxis = list(title = list(font = list(color = "#222222")), tickfont = list(color = "#222222")),
        yaxis = list(title = list(font = list(color = "#222222")), tickfont = list(color = "#222222")),
        colorbar = list(tickfont = list(color = "#222222"), title = list(font = list(color = "#222222")))
      )
  })
  
  # STRONA P9 (dawna P11): INTERAKTYWNY WYKRES RADAROWY
  output$plot_p11_radar <- renderPlotly({
    gatunki_cel <- c("edm", "electro", "electronic")
    dane_radar <- df %>%
      filter(track_genre %in% gatunki_cel) %>%
      group_by(track_genre) %>%
      summarise(
        Taneczność = mean(danceability), Energia = mean(energy),
        Pozytywność = mean(valence), Akustyczność = mean(acousticness),
        Instrumentalność = mean(instrumentalness), .groups = "drop"
      )
    
    plot_ly(type = 'scatterpolar', fill = 'toself') %>%
      add_trace(
        r = as.numeric(dane_radar[dane_radar$track_genre == "edm", 2:6]),
        theta = colnames(dane_radar)[2:6], name = "EDM",
        fillcolor = 'rgba(255, 183, 197, 0.3)', line = list(color = '#FF8DA1', width = 3)
      ) %>%
      add_trace(
        r = as.numeric(dane_radar[dane_radar$track_genre == "electro", 2:6]),
        theta = colnames(dane_radar)[2:6], name = "Electro",
        fillcolor = 'rgba(178, 242, 187, 0.3)', line = list(color = '#8CE99A', width = 3)
      ) %>%
      add_trace(
        r = as.numeric(dane_radar[dane_radar$track_genre == "electronic", 2:6]),
        theta = colnames(dane_radar)[2:6], name = "Electronic",
        fillcolor = 'rgba(165, 216, 255, 0.3)', line = list(color = '#74C0FC', width = 3)
      ) %>%
      layout(
        polar = list(
          radialaxis = list(visible = TRUE, range = c(0, 1), gridcolor = "#555555", tickfont = list(color = "#222222")),
          angularaxis = list(tickfont = list(size = 12, color = "#222222"))
        ),
        showlegend = TRUE, paper_bgcolor = "white", plot_bgcolor = "white",
        legend = list(font = list(color = "#222222"))
      )
  })
}

# ==============================================================================
# 5. URUCHOMIENIE APLIKACJI
# ==============================================================================
shinyApp(ui = ui, server = server)
