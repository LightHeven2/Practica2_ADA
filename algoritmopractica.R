limpiar_transacciones <- function(df) {
  # =========================================================================
  # COMPLEJIDAD TEMPORAL TOTAL: O(n^2) - Cuadrática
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
  # Justificación: rep(FALSE, n) crea un vector de tamaño n.
  # Complejidad Espacial: O(n)
  # Justificación: El vector 'eliminar' ocupa memoria proporcional a n.
  # -------------------------------------------------------------------------
  eliminar <- rep(FALSE, nrow(df_proc))
  n <- nrow(df_proc)
  max_id_global <- max(df_proc$num, na.rm = TRUE)
  
  # -------------------------------------------------------------------------
  # 4. ALGORITMO DE BÚSQUEDA (Bucles Anidados)
  # Complejidad Temporal: O(n^2) - DOMINANTE
  # Justificación:
  #   - Bucle externo: se ejecuta n veces (i = 1 hasta n)
  #   - Bucle interno: se ejecuta (n-i) veces en cada iteración externa
  #   - Total de iteraciones: (n-1) + (n-2) + ... + 1 = n(n-1)/2
  #   - Esto equivale a (n^2 - n)/2, que en notación Big O es O(n^2)
  #
  # Complejidad Espacial: O(1)
  # Justificación: Las variables i, j, y max_id_global son escalares.
  #                No se crea memoria adicional proporcional a n aquí.
  # -------------------------------------------------------------------------
  for (i in 1:n) {
    # Operación: O(1) - Acceso directo al vector por índice
    if (eliminar[i]) next
    
    if (i < n) {
      for (j in (i + 1):n) {
        # Operación: O(1) - Validaciones de límites y acceso al vector
        if (j > n) next 
        if (is.na(eliminar[j])) next
        if (eliminar[j]) next
        
        # Operación: O(1) - Comparaciones de strings y números
        if (df_proc$prefix[i] == df_proc$prefix[j] && 
            df_proc$num[i] == df_proc$num[j]) {
          
          # Operación: O(1) - Comparación de montos
          if (df_proc$amount[i] == df_proc$amount[j]) {
            # Operación: O(1) - Asignación booleana
            eliminar[j] <- TRUE
          } else {
            # Operación: O(1) - Incremento y asignación numérica
            max_id_global <- max_id_global + 1
            df_proc$num[j] <- max_id_global
          }
        }
      }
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
  df_final$Transaction_id <- paste0(df_final$prefix, df_final$num)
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

transactions = data.frame(
  "transaction_id" = c("T1","T2","T1","T3","T2"), 
  "amount" = c(100,200,100,300,999)
)

resultado <- limpiar_transacciones(transactions)
resultado <- resultado[,-1]
  
# =========================================================================
# RESUMEN DE COMPLEJIDAD PARA PRESENTACIÓN ACADÉMICA
# =========================================================================
#
# COMPLEJIDAD TEMPORAL (TIEMPO DE EJECUCIÓN):
# --------------------------------------------
# El algoritmo tiene complejidad O(n^2) debido a los bucles anidados.
#
# Desglose por secciones:
#   - Pre-procesamiento (Regex):      O(n)
#   - Inicialización de vectores:     O(n)
#   - Bucles anidados (núcleo):       O(n^2)  <-- TÉRMINO DOMINANTE
#   - Limpieza y filtrado final:      O(n)
#   - Retorno:                        O(1)
#
# Total: O(n) + O(n) + O(n^2) + O(n) + O(1) = O(n^2)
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
#   - df_final (resultado):           O(n)
#   - Variables escalares (i, j):     O(1)
#
# Total: O(n) + O(n) + O(n) + O(n) + O(n) + O(1) = O(n)
#
#
# NOTA SOBRE OPTIMIZACIÓN:
# ------------------------
# Este algoritmo puede optimizarse a O(n) temporal utilizando una tabla hash
# (environment en R) para almacenar los IDs ya procesados, eliminando la
# necesidad del bucle interno de búsqueda.
# =========================================================================