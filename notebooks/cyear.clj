(ns cyear
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [tablecloth.api :as tc]
   [tech.v3.dataset :as ds]
   [functions :refer [process-store-result]]))


; HISTDATA_COM_ASCII_EURUSD_M12020

(def years (range 2000 2026))


; (str "notebooks/data/DAT_ASCII_EURUSD_M1_" year ".csv")

(defn file-path [file-name year]
  (str "notebooks/data/DAT_ASCII_" file-name "_M1_" year ".csv"))

(defn file-dir-path [file-name year]
  (str "notebooks/data/HISTDATA_COM_ASCII_" file-name "_M1" year "/DAT_ASCII_" file-name "_M1_" year ".csv"))

; for years 2000 to 2025 copy file from file-dir-path to file-path
#_(doseq [year years]
    (let [src (file-dir-path "EURUSD" year)
          dest (file-path "EURUSD" year)]
      (println (.exists (io/file src)))
      (println src)
      (when (.exists (io/file src))
        (io/copy (io/file src) (io/file dest))
        (println "Copied" src "to" dest))))
(doseq [year years]
    (println "Processing year:" year)
    (process-store-result "EURUSD" year))