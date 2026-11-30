# Función para importar y procesar datos
process_data_rech4 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "RECH4.SAV")) |>  
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(hhid, idxh4, starts_with("sh11"))
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rech4_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}