(ns year
  (:require
   [clojure.java.io :as io]
   [scicloj.tableplot.v1.plotly :as plotly]
   [tablecloth.api :as tc]))

(def currency-pairs ["EURUSD" "GBPUSD" "USDJPY" "AUDUSD" "USDCAD" "USDHKD" "NZDUSD"])

(def years (range 2000 2026))

; load 
(defn file-path [file-name year]
  (str "notebooks/data/" file-name "-" year "-result.edn"))

(defn load-rendered-result [file-name year]
  (let [path (file-path file-name year)]
    (if (.exists (io/file path))
      (let [data (read-string (slurp path))]
        (tc/dataset data))
      (println "File not found:" path))))


(def all-data 
  (map (fn [year]
       (load-rendered-result "EURUSD" year))
     years))



(def merged 
  (apply tc/concat-copying all-data))

#_(-> merged 
    (tc/add-columns {:log-fast (map Math/log  (:fast merged))
                     :log-slow (map Math/log  (:slow merged))})
    (plotly/layer-point {:=x :log-fast :=y :log-slow :=z :total_profit
                       :title "Total Profit by Slow and Fast MA"
                       :x-label "Fast MA"
                       :y-label "Slow MA"
                       :z-label "Total Profit"
                       :=color :positive
                       :=coordinates :3d}))
merged

(-> merged
    ;filter:best for :positive column
    (tc/select-rows #(= (:positive %) :best))
    (tc/order-by [:year])
    ;plot line data x is year & y is :avg-fast using plotly/layer-line
    #_(plotly/layer-line
     {:=x :year :=y :avg-fast})
    #_(plotly/layer-line
     {:=x :year :=y :avg-slow})
    #_(plotly/layer-line
     {:=x :year :=y :avg-ratio})
    (plotly/layer-line
     {:=x :year :=y :profit-per-trade}))
    

(-> merged
    ;filter:best for :positive column
    (tc/order-by [:year])

    (plotly/splom
     {:=color :positive
      :=colnames [:avg-fast :avg-slow :avg-ratio :year]}))

; # Next steps  
; ## Clustering the results
; ## Sliding windows optimization