
# Falta -------------------------------------------------------------------

# Generar una alerta cuando las fechas coincidan con los festivos
# Generar una mejor estructura de archivos
# Estandarizar la tablad e entrada.
# Estandarizar para consumir calendarios de google
# Revisar los locales para que se genereen los días automágicamente

# Libs --------------------------------------------------------------------

library("readxl")
library("stringr")
library("forcats")
library("dplyr")
library("ggplot2")
library("tidyr", exclude = "extract")
library("forcats")
library("lubridate")
library("magrittr")


# First table -------------------------------------------------------------


initial <- as.Date("2026/01/1")
final <- as.Date("2026/05/30")
seq.Date(from = initial, to = final, by = "day") -> all_days

tibble(
  dia_num = 1:7,
  dia_nom = c("lunes", "martes", "miércoles", "jueves", "viernes", "sábado", "domingo"),
  dia_fct = fct_reorder(dia_nom, dia_num),
  dia_abr = fct_reorder(c("Lu", "Ma", "Mi", "Ju", "Vi", "Sa", "Do"), dia_num, mean)
) -> dias_semana

tibble(
  mes_num = all_days %>% month() %>% unique,
  mes_abr = all_days %>% month(label = TRUE) %>% unique,
  mes_nom = all_days %>% month(label = TRUE, abbr = FALSE) %>% unique %>% fct_relabel(str_to_sentence)
) -> meses


tibble(the_date = all_days) %>%
  mutate(
    the_week = - isoweek(the_date),
    mes_num = month(the_date),
    dia_nom = weekdays(the_date),
    the_day = day(the_date)
  ) %>%
  inner_join(
    dias_semana
  ) %>%
  inner_join(
    meses
  ) %>%
  rename(
    the_month = mes_nom,
    the_week_day = dia_fct
  ) -> initial_tibble


read_excel("01_data/2026-I_clase_cal.xlsx", sheet = "cursos") %>%
  mutate(
    curso_nom = fct_inorder(curso_nom) %>% fct_relabel(str_wrap, 24)
  ) %>%  na.omit() -> tabla_cursos


# read_excel("calendario/calendario.xlsx", sheet = "cronograma") %>% # View
read_excel("01_data/2026-I_clase_cal.xlsx", sheet = "cronograma") %>%
  inner_join(tabla_cursos) %>% # View
  mutate(
    the_date = as_date(fecha),
  ) -> calendario

# Esto qué?
calendario %>% pull(version) %>% unique -> VERSION


get_gr <- function(VERSION){
  
  initial_tibble %>%
    full_join(
      filter(calendario, version %in% c(VERSION, "FES"))
    ) %>% # View
    mutate(
      curso_nom = fct_na_value_to_level(curso_nom, "Libre"),
      curso_id = replace_na(curso_id, "libre"),
      curso_col = replace_na(curso_col, "#444444")
    ) %>%
    filter(
      the_week_day != "domingo", curso_nom != "Taller"
    ) -> calendario_version
  
  calendario_version %>% 
    group_by(the_month) %>% 
    summarise(
      week_max = max(the_week) + 1,
      week_min = min(the_week) - 1,
    ) -> tb_limits
  
  calendario_version %>%
    select(curso_id, curso_nom, curso_col) %>%
    na.omit() %>%
    unique() %>%
    arrange(curso_nom) %$%
    setNames(curso_col, curso_id) -> colores
  
  col_cur <- unname(colores)
  
  ggplot() +
    geom_blank(aes(y = week_max), tb_limits) +
    geom_blank(aes(y = week_min), tb_limits) +
    # geom_point(aes(y = week_max), tb_limits) +
    geom_text(
      aes(x = dia_abr, y = the_week, label = the_day), 
      calendario_version %>% filter(curso_id == "libre"),
      size = 4,
      colour = "#222222"
    ) +
    geom_point(
      aes(x = dia_abr, y = the_week, fill = curso_nom),
      stroke = NA,
      # aes(x = dia_abr, y = the_week, colour = curso_nom),
      calendario_version %>% filter(curso_id != "libre"), 
      size = 8, shape = 21,
    ) +
    # geom_tile(aes(fill = curso_nom), calendario_version, colour = "#666666", linejoin = "round") +#, key_glyph = "rect") +
    geom_text(
      aes(x = dia_abr, y = the_week, label = the_day), 
      calendario_version %>% filter(curso_id != "libre"),
      size = 3,
      colour = "#ffffff"
    ) +
    scale_fill_manual(
      values = col_cur[1:6],
      guide = guide_legend(ncol = 3, title = "Curso", position = "bottom", byrow = TRUE)
    ) +
    scale_x_discrete(position = "top") +
    coord_cartesian(clip = "off") +
    theme_void() +
    facet_wrap( ~the_month, ncol = 2, scales = "free_y") +
    theme(
      axis.text.x = element_text(colour = "#444444", face = "bold", size = 10),
      # plot.background = element_rect(fill = "#e6e6e6", colour = "#e6e6e6"),
      plot.background = element_rect(fill = "#F7F2DF", colour = "#F7F2DF"),
      plot.margin = unit(rep(c(5, 10), 2), units = "mm"),
      panel.spacing = unit(5, units = "mm"),
      # strip.background = element_rect(fill = "#e6e6e6", colour = "#e6e6e6"),
      # panel.background = element_rect(fill = "#444444", colour = "#444444"),
      strip.placement = "outside",
      # strip.text = element_text(colour = "#444444", face = "bold", size = 12),
      # legend.title = element_text(colour = "#444444", face = "bold", size = 12),
      # legend.text = element_text(colour = "#444444", size = 10),
      # legend.box.spacing = unit(15, "mm"),
    )
}


calendario %$%
  unique(version) %>% # "["(1) -> VERSION
  lapply(get_gr) -> gr


gr

