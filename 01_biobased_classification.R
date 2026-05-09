# ============================================================================
# 01_biobased_classification.R
# 
# Clasificación bio-based para HS6 (revisión 2017).
# Aproximación pragmática basada en literatura JRC/nova-Institute y papers de 
# bioeconomía aplicada al comercio internacional.
#
# Autor: Mauricio Quiñones-Dominguez
# Fecha: Mayo-2026
# ============================================================================

# ----------------------------------------------------------------------------
# CAPÍTULOS HS COMPLETAMENTE BIO-BASED (peso 1.0)
# ----------------------------------------------------------------------------
# Sección I  - Animales vivos y productos del reino animal (Cap. 01-05)
# Sección II - Productos del reino vegetal (Cap. 06-14)
# Sección III - Grasas y aceites animales o vegetales (Cap. 15)
# Sección IV - Alimentos preparados, bebidas, tabaco (Cap. 16-24)
# Sección VIII - Pieles, cueros (Cap. 41-43)
# Sección IX - Madera, corcho, materias trenzables (Cap. 44-46)
# Sección X  - Pasta de madera, papel (Cap. 47-49)
# Sección XI - Textiles naturales (Cap. 50-53)
# ----------------------------------------------------------------------------

fully_bio_chapters <- c(
  # Sección I - Animal
  "01" = "Animales vivos",
  "02" = "Carne y despojos comestibles",
  "03" = "Pescados y crustáceos",
  "04" = "Lácteos, huevos, miel",
  "05" = "Otros productos de origen animal",
  # Sección II - Vegetal
  "06" = "Plantas vivas, flores",
  "07" = "Hortalizas",
  "08" = "Frutas y frutos comestibles",
  "09" = "Café, té, especias",
  "10" = "Cereales",
  "11" = "Productos de molinería, malta, almidones",
  "12" = "Semillas y frutos oleaginosos",
  "13" = "Gomas, resinas, jugos vegetales",
  "14" = "Materias trenzables vegetales",
  # Sección III - Grasas y aceites
  "15" = "Grasas y aceites animales o vegetales",
  # Sección IV - Alimentos preparados
  "16" = "Preparaciones de carne, pescado",
  "17" = "Azúcares y confitería",
  "18" = "Cacao y sus preparaciones",
  "19" = "Preparaciones de cereales, harina",
  "20" = "Preparaciones de hortalizas, frutas",
  "21" = "Preparaciones alimenticias diversas",
  "22" = "Bebidas, líquidos alcohólicos, vinagre",
  "23" = "Residuos de industrias alimentarias, alimentos para animales",
  "24" = "Tabaco",
  # Sección VIII - Pieles
  "41" = "Pieles (excepto la peletería) y cueros",
  "42" = "Manufacturas de cuero",
  "43" = "Peletería y confecciones de peletería",
  # Sección IX - Madera
  "44" = "Madera, carbón vegetal, manufacturas de madera",
  "45" = "Corcho y sus manufacturas",
  "46" = "Manufacturas de espartería o cestería",
  # Sección X - Papel
  "47" = "Pasta de madera o de otras materias fibrosas celulósicas",
  "48" = "Papel y cartón",
  "49" = "Productos editoriales, libros, periódicos",
  # Sección XI - Textiles naturales
  "50" = "Seda",
  "51" = "Lana, pelo fino u ordinario",
  "52" = "Algodón",
  "53" = "Demás fibras textiles vegetales (lino, cáñamo, yute, etc.)"
)

# ----------------------------------------------------------------------------
# PRODUCTOS HS6 ESPECÍFICOS BIO-BASED FUERA DE LOS CAPÍTULOS ANTERIORES
# ----------------------------------------------------------------------------
# Identificados como bio-based en literatura JRC/nova y estudios de bioeconomía.
# Códigos HS17 (revisión 2017).
# ----------------------------------------------------------------------------

additional_bio_hs6 <- c(
  # Cap. 29 - Productos químicos orgánicos bio-based
  "290543" = "Manitol",
  "290544" = "D-glucitol (sorbitol)",
  "291814" = "Ácido cítrico",
  "291815" = "Sales y ésteres del ácido cítrico",
  "292242" = "Ácido glutámico y sus sales",
  "292249" = "Otros aminoácidos",
  "293621" = "Vitaminas A",
  "293622" = "Vitamina B1",
  "293623" = "Vitamina B2",
  "293624" = "Ácido D- o DL-pantoténico (B3 o B5)",
  "293625" = "Vitamina B6",
  "293626" = "Vitamina B12",
  "293627" = "Vitamina C",
  "293628" = "Vitamina E",
  "293629" = "Otras vitaminas",
  "294110" = "Penicilinas",
  "294120" = "Estreptomicinas",
  "294130" = "Tetraciclinas",
  "294140" = "Cloranfenicol",
  "294150" = "Eritromicina",
  "294190" = "Otros antibióticos",
  
  # Cap. 30 - Productos farmacéuticos biológicos
  "300210" = "Antisueros y otras fracciones de la sangre",
  "300220" = "Vacunas para humanos",
  "300230" = "Vacunas para veterinaria",
  "300290" = "Otros productos del Cap. 30 biológicos",
  
  # Cap. 33 - Aceites esenciales
  "330111" = "Aceites esenciales de bergamota",
  "330112" = "Aceites esenciales de naranja",
  "330113" = "Aceites esenciales de limón",
  "330119" = "Otros aceites esenciales de agrios",
  "330124" = "Aceites esenciales de menta",
  "330125" = "Otros aceites esenciales de mentas",
  "330129" = "Otros aceites esenciales",
  "330130" = "Resinoides",
  "330190" = "Subproductos de aceites esenciales",
  
  # Cap. 35 - Materias albuminoideas, almidones modificados
  "350110" = "Caseína",
  "350190" = "Caseinatos y otros derivados de caseína",
  "350211" = "Ovoalbúmina seca",
  "350219" = "Otra ovoalbúmina",
  "350220" = "Lactoalbúmina",
  "350290" = "Otras albúminas",
  "350300" = "Gelatinas y sus derivados",
  "350400" = "Peptonas y otras materias proteicas",
  "350510" = "Dextrina y otros almidones modificados",
  "350520" = "Colas a base de almidones, dextrina",
  "350610" = "Productos para uso como colas",
  "350710" = "Cuajo y sus concentrados",
  "350790" = "Enzimas, preparaciones enzimáticas",
  
  # Cap. 38 - Productos diversos de las industrias químicas
  "380510" = "Esencia de trementina (de pino)",
  "380590" = "Otras esencias de aceites de coníferas",
  "380610" = "Colofonia y ácidos resínicos",
  "380620" = "Sales de colofonia",
  "380630" = "Gomas éster",
  "380690" = "Otras resinas naturales modificadas",
  "380700" = "Alquitranes de madera, aceites de alquitrán de madera",
  
  # Cap. 96 - Manufacturas diversas
  "960110" = "Marfil trabajado",
  "960190" = "Hueso, concha, cuerno trabajados",
  "960200" = "Materias vegetales o minerales para tallar",
  "960310" = "Escobas y escobillas de ramillas vegetales"
)

# ----------------------------------------------------------------------------
# FUNCIÓN: is_biobased
# 
# Dado un vector de códigos HS6 (caracteres de 6 dígitos), retorna un vector
# lógico indicando si cada código es bio-based según la clasificación v1.
# ----------------------------------------------------------------------------

is_biobased <- function(hs6_codes) {
  # Asegurar que son strings de 6 caracteres con ceros a la izquierda
  hs6_codes <- formatC(as.character(hs6_codes), width = 6, flag = "0")
  
  # Extraer capítulo (primeros 2 dígitos)
  chapters <- substr(hs6_codes, 1, 2)
  
  # Test 1: ¿el capítulo está en fully_bio_chapters?
  in_full_chapter <- chapters %in% names(fully_bio_chapters)
  
  # Test 2: ¿el código completo está en additional_bio_hs6?
  in_additional <- hs6_codes %in% names(additional_bio_hs6)
  
  in_full_chapter | in_additional
}

# ----------------------------------------------------------------------------
# Construir tabla de clasificación y guardarla
# ----------------------------------------------------------------------------

build_classification_table <- function() {
  # Capítulos completos
  df_chapters <- data.frame(
    hs_chapter = names(fully_bio_chapters),
    hs6 = NA_character_,
    scope = "full_chapter",
    description = unname(fully_bio_chapters),
    bio_weight = 1.0,
    stringsAsFactors = FALSE
  )
  # Productos específicos
  df_specific <- data.frame(
    hs_chapter = NA_character_,
    hs6 = names(additional_bio_hs6),
    scope = "specific_hs6",
    description = unname(additional_bio_hs6),
    bio_weight = 1.0,
    stringsAsFactors = FALSE
  )
  rbind(df_chapters, df_specific)
}

# ============================================================================
# TESTS
# ============================================================================
# Si ejecutas este script directamente con source("01_biobased_classification.R"),
# verás los resultados de los tests. Si solo lo invocas para usar las funciones,
# los tests se omiten.

if (sys.nframe() == 0) {
  cat("=== Clasificación bio-based v1 ===\n")
  df <- build_classification_table()
  cat("Capítulos completos bio-based:", sum(df$scope == "full_chapter"), "\n")
  cat("Productos HS6 específicos adicionales:", sum(df$scope == "specific_hs6"), "\n")
  cat("Total entradas:", nrow(df), "\n\n")
  
  cat("Tests rápidos:\n")
  test_codes <- c(
    "090111" = "Café sin tostar",
    "440710" = "Madera aserrada de coníferas",
    "520100" = "Algodón sin cardar",
    "271019" = "Aceites de petróleo",
    "847330" = "Partes de máquinas de procesamiento",
    "220710" = "Alcohol etílico (etanol)",
    "330111" = "Aceite esencial de bergamota",
    "390110" = "Polietileno"
  )
  results <- is_biobased(names(test_codes))
  for (i in seq_along(test_codes)) {
    label <- ifelse(results[i], "BIO    ", "no-bio ")
    cat(sprintf("  %s -> %s (%s)\n", names(test_codes)[i], label, test_codes[i]))
  }
}
