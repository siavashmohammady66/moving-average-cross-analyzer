(ns results
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [tablecloth.api :as tc]
   [tech.v3.dataset :as ds]))

(def currency-pairs ["EURUSD" "GBPUSD" "USDJPY" "AUDUSD" "USDCAD" "USDHKD" "NZDUSD"])

; load 
(defn file-path [file-name]
  (str "notebooks/data/" file-name "-result.edn"))

(defn load-rendered-result [file-name]
  (let [path (file-path file-name)]
    (if (.exists (io/file path))
      (let [data (read-string (slurp path))]
        (tc/dataset data))
      (println "File not found:" path))))


(map (fn [pair]
       (println pair)
       (load-rendered-result pair))
     currency-pairs)