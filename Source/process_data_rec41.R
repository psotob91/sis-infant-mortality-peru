# Función para importar y procesar datos
process_data_rec41 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "REC41.SAV")) |>  
    mutate(M13b = as.character(M13), 
           M14b = as.character(M14), 
           M71b = as.character(M71)) |> 
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(caseid, midx, m2a:m2c, m2n, m13, m13b, m14, m14b, m15, m3a:m3c, m3n, m62:m64, 
                  m66, m68, m70:m73, m71b)
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rec41_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}