# Función para importar y procesar datos
process_data_rec21 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "REC21.SAV")) |>  
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(caseid, bidx, bord, b0, b1, b2, , b3, b4:b8, b16) 
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rec21_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}


mutate(HV105 = `attr<-`(HV105, "labels", NULL))