limpiar_transacciones_optimizado <- function(df) {
  # =========================================================================
  # COMPLEJIDAD TEMPORAL TOTAL: O(n) - Lineal
  # COMPLEJIDAD ESPACIAL TOTAL: O(n) - Lineal
  # =========================================================================
  
  # -------------------------------------------------------------------------
  # 1. IMPORTAMOS VALORES (Copiamos para no modificar el original)
  # Complejidad Temporal: O(n)
  # Justificación: La asignación de un data.frame copia todas las n filas.
  # -------------------------------------------------------------------------
  df_proc <- df
  
  # -------------------------------------------------------------------------
  # 2. SEPARAR ID CON EXPRESIONES REGULARES
  # Complejidad Temporal: O(n)
  # Justificación: La función sub() se aplica a cada una de las n filas.
  #                Cada operación regex es O(1) para strings cortos.
  # Complejidad Espacial: O(n)
  # Justificación: Se crean 2 columnas temporales (prefix y num) de tamaño n.
  # -------------------------------------------------------------------------
  df_proc$prefix <- sub("([A-Za-z]+)([0-9]+)", "\\1", df_proc$transaction_id)
  df_proc$num <- as.integer(sub("([A-Za-z]+)([0-9]+)", "\\2", df_proc$transaction_id))
  
  # -------------------------------------------------------------------------
  # 3. INICIALIZACIÓN DE ESTRUCTURAS AUXILIARES
  # Complejidad Temporal: O(n)
  # Justificación: 
  #   - rep(FALSE, n) crea un vector de tamaño n.
  #   - max() recorre n elementos para encontrar el máximo.
  #   - new.env() crea un environment vacío en O(1).
  # Complejidad Espacial: O(n)
  # Justificación: 
  #   - Vector 'eliminar' ocupa memoria proporcional a n.
  #   - Environment 'hash_ids' almacenará máximo n entradas.
  # -------------------------------------------------------------------------
  eliminar <- rep(FALSE, nrow(df_proc))
  n <- nrow(df_proc)
  max_id_global <- max(df_proc$num, na.rm = TRUE)
  hash_ids <- new.env(hash = TRUE, parent = emptyenv())
  
  # -------------------------------------------------------------------------
  # 4. ALGORITMO OPTIMIZADO CON TABLA HASH (Bucle Único)
  # Complejidad Temporal: O(n) - DOMINANTE
  # Justificación:
  #   - Bucle único: se ejecuta n veces (i = 1 hasta n)
  #   - Operaciones con environment (hash): O(1) en promedio
  #     * exists(): Verificación de existencia en tabla hash
  #     * get(): Obtención de valor desde tabla hash
  #     * assign(): Asignación de valor en tabla hash
  #   - Total de iteraciones: n
  #   - Esto equivale a O(n) en notación Big O
  #
  # Complejidad Espacial: O(n)
  # Justificación: El environment 'hash_ids' almacena máximo n entradas.
  #                Cada entrada contiene: ID, amount, y posición original.
  # -------------------------------------------------------------------------
  for (i in 1:n) {
    # Operación: O(1) - Acceso directo al vector por índice
    if (eliminar[i]) next
    
    # Operación: O(1) - Creación de clave única para la tabla hash
    clave_id <- paste0(df_proc$prefix[i], "_", df_proc$num[i])
    
    # Operación: O(1) - Verificación de existencia en tabla hash
    if (exists(clave_id, envir = hash_ids)) {
      # Operación: O(1) - Recuperación de datos almacenados en hash
      registro_previo <- get(clave_id, envir = hash_ids)
      
      # Operación: O(1) - Comparación de montos
      if (registro_previo$amount == df_proc$amount[i]) {
        # Operación: O(1) - Marcado para eliminación (duplicado exacto)
        eliminar[i] <- TRUE
      } else {
        # Operación: O(1) - Generación de nuevo ID único
        max_id_global <- max_id_global + 1
        df_proc$num[i] <- max_id_global
        
        # Operación: O(1) - Actualización de hash con nuevo ID
        nueva_clave <- paste0(df_proc$prefix[i], "_", df_proc$num[i])
        assign(nueva_clave, 
               list(amount = df_proc$amount[i], posicion = i), 
               envir = hash_ids)
      }
    } else {
      # Operación: O(1) - Primer registro de este ID, se almacena en hash
      assign(clave_id, 
             list(amount = df_proc$amount[i], posicion = i), 
             envir = hash_ids)
    }
  }
  
  # -------------------------------------------------------------------------
  # 5. LIMPIEZA FINAL (Filtrado y Reconstrucción)
  # Complejidad Temporal: O(n)
  # Justificación:
  #   - df_proc[!eliminar, ] recorre n filas para filtrar.
  #   - paste0() se aplica a cada fila restante (máximo n).
  #   - Eliminar columnas es O(1) en R (solo modifica metadata).
  # Complejidad Espacial: O(n)
  # Justificación: Se crea un nuevo data.frame df_final de tamaño <= n.
  # -------------------------------------------------------------------------
  df_final <- df_proc[!eliminar, ]
  df_final$transaction_id <- paste0(df_final$prefix, df_final$num)
  df_final$prefix <- NULL
  df_final$num <- NULL
  rownames(df_final) <- NULL
  
  # -------------------------------------------------------------------------
  # 6. RETORNO
  # Complejidad Temporal: O(1)
  # Justificación: Retornar una referencia al objeto es constante.
  # -------------------------------------------------------------------------
  return(df_final)
}

library(jsonlite)
transaction_data <- fromJSON("/home/lightheven2/Escritorio/transaction_data.json")
resultado <- limpiar_transacciones_optimizado(transaction_data)

# =========================================================================
# RESUMEN DE COMPLEJIDAD PARA PRESENTACIÓN ACADÉMICA
# =========================================================================
#
# COMPLEJIDAD TEMPORAL (TIEMPO DE EJECUCIÓN):
# --------------------------------------------
# El algoritmo tiene complejidad O(n) debido al uso de tabla hash.
#
# Desglose por secciones:
#   - Pre-procesamiento (Regex):      O(n)
#   - Inicialización de estructuras:  O(n)
#   - Bucle único con hash (núcleo):  O(n)  <-- TÉRMINO DOMINANTE
#   - Limpieza y filtrado final:      O(n)
#   - Retorno:                        O(1)
#
# Total: O(n) + O(n) + O(n) + O(n) + O(1) = O(n)
#
#
# COMPLEJIDAD ESPACIAL (MEMORIA UTILIZADA):
# -----------------------------------------
# El algoritmo tiene complejidad O(n) en espacio auxiliar.
#
# Desglose por estructuras:
#   - df_proc (copia del input):      O(n)
#   - Columnas temporales (prefix):   O(n)
#   - Columnas temporales (num):      O(n)
#   - Vector eliminar:                O(n)
#   - Environment hash_ids:           O(n)
#   - df_final (resultado):           O(n)
#   - Variables escalares (i, clave): O(1)
#
# Total: O(n) + O(n) + O(n) + O(n) + O(n) + O(n) + O(1) = O(n)
#
#
# COMPARACIÓN DE RENDIMIENTO:
# ---------------------------
# | Cantidad (n) | Versión O(n²)    | Versión O(n)     | Mejora      |
# |--------------|------------------|------------------|-------------|
# | 100          | ~5,000 ops       | ~100 ops         | 50x         |
# | 1,000        | ~500,000 ops     | ~1,000 ops       | 500x        |
# | 10,000       | ~50,000,000 ops  | ~10,000 ops      | 5,000x      |
# | 100,000      | ~5,000,000,000   | ~100,000 ops     | 50,000x     |
#
#
# VENTAJAS DE LA TABLA HASH:
# --------------------------
# 1. Búsqueda de IDs existentes: O(1) vs O(n) en búsqueda lineal
# 2. No requiere bucles anidados para comparar registros
# 3. Escalabilidad significativamente mejor para grandes volúmenes
#
# DESVENTAJAS:
# ------------
# 1. Mayor consumo de memoria por almacenar el environment
# 2. Complejidad de implementación ligeramente mayor
# =========================================================================