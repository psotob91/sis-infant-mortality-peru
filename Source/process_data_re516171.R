# Función para importar y procesar datos
process_data_re516171 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "RE516171.SAV")) |>  
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(caseid, v501, v502, v503, v511, v512, v701, v705, v731)
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_re516171_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}