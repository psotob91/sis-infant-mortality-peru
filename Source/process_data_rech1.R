# Función para importar y procesar datos
process_data_rech1 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "RECH1.SAV")) |>  
    mutate(HV105 = `attr<-`(HV105, "labels", NULL)) |> 
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(hhid, hvidx, hv104, hv105, hv106, hv116, starts_with("qh13a"))
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rech1_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}