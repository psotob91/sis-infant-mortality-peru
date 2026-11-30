# Función para importar y procesar datos
process_data_rech0 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "RECH0.SAV")) |>  
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(hhid, hv001:hv015, hv020:hv026, hv040, hv043, hv044)
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rech0_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}