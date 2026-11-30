# Función para importar y procesar datos
process_data_rec0111 <- function(year) {
  
  # Importar datos
  data <- import(here("Data", "Raw", as.character(year), "REC0111.SAV")) |>  
    mutate(V152 = `attr<-`(V152, "labels", NULL)) |> 
    rio::characterize() |> 
    janitor::clean_names()
  
  # Filtrar variables de interés
  data_sel <- data  |>  
    dplyr::select(caseid:v004, v005, v008, v012, v013, v015, v021, v022, 
                  v023:v026, v034, v040, v101, 
                  v102, v106, v130, v131, v155, v190, v191)
  
  data_sel <- data_sel |> 
    mutate(v022 = as.character(v022))
  
  # Añadir una columna para el año
  data_sel <- data_sel |> 
    mutate(year = year)
  
  # Guardar datos
  rio::export(data_sel, here("Data", "Tidy", paste0(as.character(year), "_rec0111_sel.rds")))
  
  # Devolver data_sel para que pueda ser recolectado en la lista
  return(data_sel)
}