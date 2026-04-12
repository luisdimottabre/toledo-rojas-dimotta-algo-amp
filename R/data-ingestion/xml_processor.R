# =============================================================================
# adv_01_explore.R  (v2 — corregido para jerarquía Firms > Firm)
# FASE 1: Entender la estructura del XML del Form ADV
# =============================================================================

library(xml2)
library(tidyverse)
library(here)

# -----------------------------------------------------------------------------
# 0. CONFIGURACIÓN
# -----------------------------------------------------------------------------
explorar_adv <- function(nombre_archivo) {
  
  xml_path <- here("data", "external", nombre_archivo)
  
  # -----------------------------------------------------------------------------
  # 1. CARGA
  # -----------------------------------------------------------------------------
  cat("=== CARGANDO XML ===\n")
  doc  <- read_xml(xml_path)
  root <- xml_root(doc)
  
  cat("\nNodo raíz:", xml_name(root), "\n")
  
  # -----------------------------------------------------------------------------
  # 2. CONFIRMAR JERARQUÍA REAL
  # Root → Firms (contenedores) → Firm (registros individuales)
  # -----------------------------------------------------------------------------
  cat("\n=== NIVEL 1: Hijos del root (contenedores) ===\n")
  contenedores <- xml_children(root)
  cat("Cantidad:", length(contenedores), "\n")
  cat("Nombres únicos:", paste(unique(xml_name(contenedores)), collapse = ", "), "\n")
  
  cat("\n=== NIVEL 2: Hijos de un contenedor (registros individuales) ===\n")
  primer_contenedor <- contenedores[[1]]
  cat("Nombre del contenedor:", xml_name(primer_contenedor), "\n")
  registros_muestra <- xml_children(primer_contenedor)
  cat("Registros en el primer contenedor:", length(registros_muestra), "\n")
  cat("Nombre del registro individual:", unique(xml_name(registros_muestra)), "\n")
  
  # -----------------------------------------------------------------------------
  # 3. EXTRAER TODOS LOS REGISTROS DIRECTAMENTE (saltamos los contenedores)
  # -----------------------------------------------------------------------------
  cat("\n=== EXTRAYENDO TODOS LOS NODOS <Firm> ===\n")
  firmas <- xml_find_all(doc, ".//Firm")
  cat("Total de firmas en el archivo:", length(firmas), "\n")
  
  # -----------------------------------------------------------------------------
  # 4. MAPEAR CAMPOS DISPONIBLES EN UNA FIRMA
  # Bajamos al primer <Firm> y listamos todos sus descendientes únicos
  # -----------------------------------------------------------------------------
  cat("\n=== CAMPOS EN UN REGISTRO INDIVIDUAL (primera firma) ===\n")
  primera_firma <- firmas[[1]]
  
  # Todos los tags descendientes
  todos_tags_firma <- xml_find_all(primera_firma, ".//*") |>
    xml_name() |> unique() |> sort()
  
  cat("Tags únicos dentro de un <Firm>:\n")
  print(todos_tags_firma)
  
  # -----------------------------------------------------------------------------
  # 5. PREVIEW LEGIBLE DE LAS PRIMERAS 3 FIRMAS
  # Solo campos de texto directo (hijos inmediatos), sin anidar
  # -----------------------------------------------------------------------------
  cat("\n=== PREVIEW PRIMERAS 3 FIRMAS (campos de primer nivel) ===\n")
  
  preview <- map_dfr(firmas[1:3], function(firma) {
    hijos   <- xml_children(firma)
    # Solo tomamos hijos que sean texto puro (sin sub-nodos)
    es_hoja <- map_lgl(hijos, ~ length(xml_children(.x)) == 0)
    hijos_hoja <- hijos[es_hoja]
    
    if (length(hijos_hoja) == 0) return(tibble(.rows = 1))
    
    valores <- xml_text(hijos_hoja)
    nombres <- xml_name(hijos_hoja)
    setNames(as.list(valores), nombres) |> as_tibble()
  })
  
  cat("Columnas disponibles:\n")
  print(names(preview))
  cat("\nContenido:\n")
  glimpse(preview)
  
  # -----------------------------------------------------------------------------
  # 6. BUSCAR TAGS RELACIONADOS CON ITEM 5 (estrategia de inversión)
  # Item 5 = "Information About Your Advisory Business" → aquí está el tipo
  # de estrategia (cuantitativa, sistemática, etc.)
  # -----------------------------------------------------------------------------
  cat("\n=== TODOS LOS TAGS ÚNICOS EN EL DOCUMENTO ===\n")
  todos_tags_doc <- xml_find_all(doc, ".//*") |>
    xml_name() |> unique() |> sort()
  cat("Total de tags únicos:", length(todos_tags_doc), "\n")
  
  keywords <- c("strat", "quant", "system", "algo", "method", "type",
                "item5", "item8", "invest", "approach", "style",
                "advisory", "client", "assets", "aum")
  
  relevantes <- todos_tags_doc[str_detect(tolower(todos_tags_doc),
                                          paste(keywords, collapse = "|"))]
  cat("\nTags potencialmente relevantes para estrategia:\n")
  print(relevantes)
  
  # -----------------------------------------------------------------------------
  # 7. EXPLORAR VALORES DE UN TAG ESPECÍFICO
  # Una vez que identifiques el tag de estrategia en el paso 6, usá esto
  # -----------------------------------------------------------------------------
  explorar_tag <- function(tag_name) {
    nodos <- xml_find_all(doc, paste0(".//", tag_name))
    if (length(nodos) == 0) {
      cat(paste0("  Tag '", tag_name, "' → no encontrado.\n"))
      return(invisible(NULL))
    }
    valores_unicos <- xml_text(nodos) |> unique()
    cat(paste0("\n  Tag: '", tag_name, "' — ",
               length(nodos), " ocurrencias, ",
               length(valores_unicos), " valores únicos\n"))
    cat("  Primeros 15 valores únicos:\n")
    print(head(valores_unicos, 15))
  }
  
  # Exploramos automáticamente todos los tags relevantes encontrados
  cat("\n=== VALORES EN TAGS RELEVANTES ===\n")
  walk(relevantes, explorar_tag)
  
  # -----------------------------------------------------------------------------
  # 8. GUARDAR MAPA COMPLETO DE TAGS COMO CSV
  # -----------------------------------------------------------------------------
  output_path <- here("data", "external", "adv_estructura_tags.csv")
  tibble(tag = todos_tags_doc) |> write_csv(output_path)
  cat(paste0("\n✓ Mapa guardado en: ", output_path, "\n"))
  
  invisible(doc)
}

# =============================================================================
# LLAMADA
# =============================================================================
explorar_adv("IA_FIRM_SEC_Feed_03_24_2026.xml")