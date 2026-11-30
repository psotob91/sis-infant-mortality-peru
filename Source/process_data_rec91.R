# Función para importar y procesar datos
process_data_rec91 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "REC91.SAV")) |>  
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(caseid:v008, v013, v015, v023:v026, v034, v040)
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rec0111_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}