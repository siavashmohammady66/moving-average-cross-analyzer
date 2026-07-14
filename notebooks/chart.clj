(ns chart
  (:require
    [demo :as demo]
    [dev :refer [monthly-profit-summary]]
    [scicloj.tableplot.v1.plotly :as plotly]
    [tablecloth.api :as tc]))


"chart"

monthly-profit-summary


;; data set is :month	:slow	:fast	:total_profit	:trades_count

;; use group by :slow	:fast & do summation of :total_profit & :trades_count

(defn aggregate-profit-by-month-slow-fast
  [trades-ds]
  (-> trades-ds
      (tc/group-by [:slow :fast])
      (tc/aggregate {:total_profit (fn [group-ds]
                                     (reduce + 0.0 (:total_profit group-ds)))
                     :trades_count (fn [group-ds]
                                     (reduce + 0.0 (:trades_count group-ds)))})
      (tc/order-by [:slow :fast])))


(def agg-profit
  (aggregate-profit-by-month-slow-fast monthly-profit-summary))


(defn save-dataset-as-edn!
  [dataset path]
  (let [rows (vec (tc/rows dataset :as-maps))]
    (spit path (pr-str rows))
    path))


#_(def agg-profit-edn-path
  (save-dataset-as-edn! agg-profit "notebooks/data/agg-profit.edn"))


;; how to normalize ratio of slow/fast to be between 0 and 1

(-> agg-profit
    ;; make :x :fast :y :slow :z :total_profit
    (tc/add-columns {:ratio (map / (:slow agg-profit) (:fast agg-profit))}))


(-> agg-profit
    ;; make :x :fast :y :slow :z :total_profit
    (tc/add-columns {:ratio (map / (:slow agg-profit) (:fast agg-profit))})
    (plotly/layer-point {:=x :fast :=y :slow :=z :total_profit
                         :title "Total Profit by Slow and Fast MA"
                         :x-label "Fast MA"
                         :y-label "Slow MA"
                         :z-label "Total Profit"
                         :=color :ratio
                         :=coordinates :3d}))


(apply max (:total_profit agg-profit))


;; 0.10549000000000075

(apply min (:total_profit agg-profit))


;; -0.17497000000000473

(apply + (:total_profit agg-profit))


;; 0.01657999999997406

(count (:total_profit agg-profit))


;; 190
(def average (/ 0.01657999999997406 190))


;; stddev of total_profit
(def std_dev
  (Math/sqrt (/ (reduce + (map #(Math/pow (- % average) 2) (:total_profit agg-profit))) (count (:total_profit agg-profit))))); 0.042905187168

average
std_dev


(defn state
  [number]
  (cond
    (> number (+ average std_dev)) :best
    (> number average) :good

    (< number (- average std_dev)) :worst
    (< number average) :bad
    :else :neutral))


(-> agg-profit
    ;; make :x :fast :y :slow :z :total_profit
    (tc/add-columns {:log-fast (map Math/log  (:fast agg-profit))
                     :log-slow (map Math/log  (:slow agg-profit))
                     :positive (map state (:total_profit agg-profit))})
    (plotly/layer-point {:=x :log-fast :=y :log-slow :=z :total_profit
                         :title "Total Profit by Slow and Fast MA"
                         :x-label "Fast MA"
                         :y-label "Slow MA"
                         :z-label "Total Profit"
                         :=color :positive
                         :=coordinates :3d}))


(-> agg-profit
    ;; make :x :fast :y :slow :z :total_profit
    (tc/add-columns {:log-fast (map Math/log  (:fast agg-profit))
                     :log-slow (map Math/log  (:slow agg-profit))
                     :positive (map state (:total_profit agg-profit))})
    (plotly/layer-point {:=x :fast :=y :slow :=z :total_profit
                         :title "Total Profit by Slow and Fast MA"
                         :x-label "Fast MA"
                         :y-label "Slow MA"
                         :z-label "Total Profit"
                         :=color :positive
                         :=coordinates :3d}))


(defn avg
  [numbers]
  (if (seq numbers)
    (/ (reduce + numbers) (count numbers))
    0))


(def clustering-result
  (-> agg-profit
      ;; make :x :fast :y :slow :z :total_profit
      (tc/add-columns {:log-fast (map Math/log  (:fast agg-profit))
                       :log-slow (map Math/log  (:slow agg-profit))
                       :ratio (map / (:slow agg-profit) (:fast agg-profit))
                       :positive (map state (:total_profit agg-profit))})
      ;; group by :positive and do summation of :total_profit & min & max of fast & slow
      (tc/group-by [:positive])



      (tc/aggregate {:total_profit (fn [group-ds]
                                     (reduce + 0.0 (:total_profit group-ds)))
                     :trades_count (fn [group-ds]
                                     (reduce + 0.0 (:trades_count group-ds)))
                     :profit-per-trade (fn [group-ds]
                                         (/ (reduce + 0.0 (:total_profit group-ds))
                                            (reduce + 0.0 (:trades_count group-ds))))
                     :avg-fast (fn [group-ds]
                                 (avg (:fast group-ds)))
                     :avg-slow (fn [group-ds]
                                 (avg (:slow group-ds)))
                     :avg-ratio (fn [group-ds]
                                  (avg (:ratio group-ds)))})
      (tc/order-by [:total_profit])))


clustering-result


(save-dataset-as-edn! clustering-result (str "notebooks/data/" demo/file-name "-result.edn"))
