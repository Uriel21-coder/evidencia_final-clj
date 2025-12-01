(ns evidencia_final.core
  (:require [clojure.edn :as edn]))

;; ============================================================
;;  Lectura de archivos (configuración y transacciones)
;; ============================================================

(defn cargar-edn
  "Leo un archivo EDN y lo convierto a estructuras de Clojure."
  [ruta]
  (edn/read-string (slurp ruta)))

(defn cargar-maquinas [ruta]
  (cargar-edn ruta))

(defn cargar-transacciones [ruta]
  (cargar-edn ruta))

;; Aquí guardo el resultado final en un archivo, para cumplir la parte de \"lee y graba\".
(defn guardar-resultado
  "Guardo el estado final de las máquinas en un archivo EDN."
  [ruta maquinas]
  (spit ruta (pr-str maquinas)))

;; ============================================================
;;  Datos de ejemplo (por si no paso archivos por parámetro)
;; ============================================================

(def maquinas-ejemplo
  [{:id "M1"
    :productos [{:codigo "A1" :nombre "papas"   :precio 15 :cant 7}
                {:codigo "B2" :nombre "soda"    :precio 20 :cant 3}
                {:codigo "C3" :nombre "galleta" :precio 10 :cant 5}]
    :dinero    [{:denom  1 :cant 10}
                {:denom  2 :cant 5}
                {:denom  5 :cant 4}
                {:denom 10 :cant 3}
                {:denom 20 :cant 2}
                {:denom 50 :cant 1}
                {:denom 100 :cant 0}
                {:denom 200 :cant 0}]
    :ventas    0}

   {:id "M2"
    :productos [{:codigo "A1" :nombre "papas" :precio 15 :cant 6}
                {:codigo "D4" :nombre "agua"  :precio 12 :cant 3}]
    :dinero    [{:denom  1 :cant 12}
                {:denom  2 :cant 6}
                {:denom  5 :cant 3}
                {:denom 10 :cant 4}
                {:denom 20 :cant 2}
                {:denom 50 :cant 1}
                {:denom 100 :cant 1}
                {:denom 200 :cant 0}]
    :ventas    0}])

(def transacciones-ejemplo
  [;; ventas normales
   {:machine "M1" :tipo :venta           :codigo "A1" :pago [10 5]}
   {:machine "M1" :tipo :venta           :codigo "B2" :pago [20]}
   {:machine "M2" :tipo :venta           :codigo "A1" :pago [10 5]}
   {:machine "M2" :tipo :venta           :codigo "D4" :pago [10 2]}
   ;; recargas y retiros
   {:machine "M1" :tipo :recarga-producto :codigo "A1" :cantidad 5}
   {:machine "M1" :tipo :recarga-efectivo :denom 10 :cantidad 3}
   {:machine "M2" :tipo :retiro-efectivo  :denom 20 :cantidad 2}
   ;; casos de error para pruebas
   {:machine "M1" :tipo :venta           :codigo "C3" :pago [10]}   ; pago insuficiente
   {:machine "M2" :tipo :venta           :codigo "Z9" :pago [20]}]) ; producto inexistente

;; ============================================================
;;  Funciones auxiliares sobre productos y dinero
;; ============================================================

(defn buscar-producto
  "Busco un producto por código dentro del inventario de la máquina."
  [codigo productos]
  (first (filter #(= codigo (:codigo %)) productos)))

(defn actualizar-productos-venta
  "Cuando se vende un producto, le resto 1 a la cantidad."
  [codigo productos]
  (map (fn [p]
         (if (= codigo (:codigo p))
           (update p :cant dec)
           p))
       productos))

(defn suma
  "Suma simple de una lista de números (me sirve para pagos)."
  [xs]
  (reduce + 0 xs))

(defn agregar-efectivo
  "Sumo las monedas/billetes pagados al inventario de dinero."
  [dinero pago]
  (map (fn [d]
         (assoc d :cant (+ (:cant d)
                           (get (frequencies pago) (:denom d) 0))))
       dinero))

(defn quitar-efectivo
  "Resto las monedas/billetes usados para el cambio."
  [dinero devolucion]
  (map (fn [d]
         (assoc d :cant (- (:cant d)
                           (get (frequencies devolucion) (:denom d) 0))))
       dinero))

(defn dar-cambio
  "Algoritmo greedy para calcular el cambio con las denominaciones disponibles.
   Si no puedo dar cambio exacto, regreso nil."
  [monto dinero]
  (loop [restante monto
         denoms   (sort-by :denom > dinero)
         usado    []]
    (cond
      (= restante 0) usado
      (empty? denoms) nil
      :else
      (let [d (first denoms)
            max-cuantos (min (:cant d) (quot restante (:denom d)))]
        (if (zero? max-cuantos)
          (recur restante (rest denoms) usado)
          (recur (- restante (* max-cuantos (:denom d)))
                 (rest denoms)
                 (into usado (repeat max-cuantos (:denom d)))))))))

;; ============================================================
;;  Procesamiento de transacciones en UNA máquina
;; ============================================================

(defn procesar-venta-con-prod
  "Proceso una venta cuando ya tengo localizado el producto."
  [{:keys [id productos dinero] :as maquina} prod codigo pago]
  (cond
    (<= (:cant prod) 0)
    (do (println "Venta rechazada en" id "- sin inventario de" codigo)
        maquina)

    (< (suma pago) (:precio prod))
    (do (println "Venta rechazada en" id "- pago insuficiente para" codigo)
        maquina)

    :else
    (if (nil? (dar-cambio (- (suma pago) (:precio prod)) dinero))
      (do (println "Venta rechazada en" id "- no hay cambio suficiente")
          maquina)
      (-> maquina
          (update :productos actualizar-productos-venta codigo)
          (update :dinero agregar-efectivo pago)
          (update :dinero quitar-efectivo
                  (dar-cambio (- (suma pago) (:precio prod)) dinero))
          (update :ventas + (:precio prod))))))

(defn procesar-venta-en-maquina
  "Valido la venta y, si el producto existe, delego a procesar-venta-con-prod."
  [{:keys [id productos] :as maquina} {:keys [codigo pago]}]
  (if (nil? (buscar-producto codigo productos))
    (do (println "Venta rechazada en" id "- producto inexistente:" codigo)
        maquina)
    (procesar-venta-con-prod
     maquina
     (buscar-producto codigo productos)
     codigo
     pago)))

(defn recarga-producto
  "Recargo existencias de un producto en la máquina."
  [maquina {:keys [codigo cantidad]}]
  (update maquina :productos
          (fn [prods]
            (map (fn [p]
                   (if (= codigo (:codigo p))
                     (update p :cant + cantidad)
                     p))
                 prods))))

(defn recarga-efectivo
  "Recargo monedas/billetes en una denominación."
  [maquina {:keys [denom cantidad]}]
  (update maquina :dinero
          (fn [dinero]
            (map (fn [d]
                   (if (= denom (:denom d))
                     (update d :cant + cantidad)
                     d))
                 dinero))))

(defn retiro-efectivo
  "Retiro monedas/billetes de una denominación (por corte de caja)."
  [maquina {:keys [denom cantidad]}]
  (update maquina :dinero
          (fn [dinero]
            (map (fn [d]
                   (if (= denom (:denom d))
                     (update d :cant - cantidad)
                     d))
                 dinero))))

(defn aplicar-transaccion-a-maquina
  "Según el tipo de transacción, llamo a la función correspondiente."
  [maquina tx]
  (case (:tipo tx)
    :venta            (procesar-venta-en-maquina maquina tx)
    :recarga-producto (recarga-producto maquina tx)
    :recarga-efectivo (recarga-efectivo maquina tx)
    :retiro-efectivo  (retiro-efectivo maquina tx)
    maquina))

(defn procesar-transacciones-maquina
  "Doblo la lista de transacciones sobre el estado de la máquina."
  [maquina transacciones]
  (reduce aplicar-transaccion-a-maquina maquina transacciones))

;; ============================================================
;;  Procesamiento de TODAS las máquinas (secuencial y paralelo)
;; ============================================================

(defn agrupar-por-maquina
  "Agrupo todas las transacciones por id de máquina."
  [transacciones]
  (group-by :machine transacciones))

(defn transacciones-para
  "Obtengo la lista de transacciones para una máquina concreta."
  [transacciones id-maquina]
  (get (agrupar-por-maquina transacciones) id-maquina []))

(defn procesar-todas-secuencial
  "Recorro la lista de máquinas una por una."
  [maquinas transacciones]
  (map (fn [m]
         (procesar-transacciones-maquina
          m
          (transacciones-para transacciones (:id m))))
       maquinas))

(defn procesar-todas-paralelo
  "Aquí es donde paralelizo: uso pmap para procesar cada máquina en paralelo."
  [maquinas transacciones]
  (doall
   (pmap (fn [m]
           (procesar-transacciones-maquina
            m
            (transacciones-para transacciones (:id m))))
         maquinas)))

;; ============================================================
;;  Estadísticas finales 
;; ============================================================

(defn total-ventas [maquinas]
  (reduce + 0 (map #(:ventas % 0) maquinas)))

;; Si el producto es nil, regreso false y evito NPE
(defn productos-bajo-inv? [producto]
  (and producto (<= (:cant producto 0) 2)))

(defn top-10-porc-maquinas
  "Saco el top ~10% de máquinas con más ventas (al menos 1)."
  [maquinas]
  (map #(select-keys % [:id :ventas])
       (take (max 1 (int (Math/ceil (* 0.1 (count maquinas)))))
             (sort-by :ventas > maquinas))))

(defn maquinas-con-productos-bajos [maquinas]
  (->> maquinas
       (filter (fn [m]
                 (some productos-bajo-inv? (:productos m))))
       (map :id)
       set))

;; CORREGIDO: también cuido posibles nil en las denominaciones
(defn denom-baja? [d]
  (and d (<= (:cant d 0) 2)))

(defn denom-llena? [d]
  (and d (>= (:cant d 0) 8)))

(defn maquinas-con-dinero-bajo [maquinas]
  (->> maquinas
       (filter (fn [m] (some denom-baja? (:dinero m))))
       (map :id)
       set))

(defn maquinas-con-dinero-lleno [maquinas]
  (->> maquinas
       (filter (fn [m] (some denom-llena? (:dinero m))))
       (map :id)
       set))

(defn resumen-estadisticas
  "Compilo las estadísticas que pide la entrega."
  [maquinas]
  {:total-ventas       (total-ventas maquinas)
   :top-10             (top-10-porc-maquinas maquinas)
   :inv-productos-bajo (maquinas-con-productos-bajos maquinas)
   :dinero-bajo        (maquinas-con-dinero-bajo maquinas)
   :dinero-lleno       (maquinas-con-dinero-lleno maquinas)})

;; ============================================================
;;  Ejecución de la simulación (secuencial + paralelo)
;; ============================================================

(defn ejecutar-simulacion
  "Corro la parte secuencial y la parte paralela, mido tiempos
   y muestro que los resultados son consistentes.
   Al final regreso el estado final secuencial para poder guardarlo."
  [maquinas-iniciales transacciones]
  (println "\n== Ejecución secuencial ==")
  (let [inicio          (System/nanoTime)
        estado-final-seq (procesar-todas-secuencial maquinas-iniciales transacciones)
        fin             (System/nanoTime)
        ms              (/ (- fin inicio) 1e6)]
    (println (format "\"Elapsed time: %.6f msecs\"" ms))
    (println "Estado final (secuencial):" estado-final-seq)
    (println "Resumen (secuencial):" (resumen-estadisticas estado-final-seq))

    (println "\n== Ejecución paralela (pmap) ==")
    (let [inicio2          (System/nanoTime)
          estado-final-par (procesar-todas-paralelo maquinas-iniciales transacciones)
          fin2             (System/nanoTime)
          ms2              (/ (- fin2 inicio2) 1e6)]
      (println (format "\"Elapsed time: %.6f msecs\"" ms2))
      (println "Estado final (paralelo):" estado-final-par)
      (println "Resumen (paralelo):" (resumen-estadisticas estado-final-par))
      (println "\n¿Resultados secuencial = paralelo?"
               (= estado-final-seq estado-final-par)))
    ;; regreso el estado final para poder guardarlo en archivo si quiero
    estado-final-seq))

;; ============================================================
;;  Función principal
;; ============================================================

(defn -main
  "Puedo correr:
     clj -M -m evidencia_final.core
   o bien:
     clj -M -m evidencia_final.core maquinas.edn transacciones.edn"
  [& args]
  (println "Simulador de máquinas expendedoras (evidencia final)")
  (println "--------------------------------------------------")
  (if (= 2 (count args))
    ;; Uso archivos externos, y además guardo el resultado en un archivo EDN.
    (let [archivo-maquinas      (first args)
          archivo-transacciones (second args)]
      (println "Cargando máquinas desde:" archivo-maquinas)
      (println "Cargando transacciones desde:" archivo-transacciones)
      (let [resultado (ejecutar-simulacion
                       (cargar-maquinas archivo-maquinas)
                       (cargar-transacciones archivo-transacciones))]
        (println "\nGuardando resultado final en: resultado_maquinas.edn")
        (guardar-resultado "resultado_maquinas.edn" resultado)))
    ;; Uso datos de ejemplo
    (do (println "Usando máquinas y transacciones de ejemplo.")
        (ejecutar-simulacion maquinas-ejemplo transacciones-ejemplo)))
  (println "\nFin de la simulación."))