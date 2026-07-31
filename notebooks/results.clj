(ns results
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [tablecloth.api :as tc]
   [scicloj.plotje.api :as pj]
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

(def ds-collection (map load-rendered-result currency-pairs))
(def merged-pairs (apply tc/concat-copying ds-collection))

merged-pairs

(-> 
 merged-pairs 
 (tc/select-rows (fn [row] (= (:positive row) :best)))
 (pj/lay-bar :pair :avg-ratio)
 (pj/options {:title "Best Positive Ratios by Currency Pair"}))

(->
 merged-pairs
 (tc/select-rows (fn [row] (= (:positive row) :good)))
 (pj/lay-bar :pair :avg-ratio)
 (pj/options {:title "Good Positive Ratios by Currency Pair"}))

(->
 merged-pairs
 (tc/select-rows (fn [row] (= (:positive row) :bad)))
 (pj/lay-bar :pair :avg-ratio)
 (pj/options {:title "Bad Positive Ratios by Currency Pair"}))

(->
 merged-pairs
 (tc/select-rows (fn [row] (= (:positive row) :worst)))
 (pj/lay-bar :pair :avg-ratio)
 (pj/options {:title "Worst Positive Ratios by Currency Pair"}))