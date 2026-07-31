(ns plotje
  (:require
    [demo :refer [pairs]]
    [dev :refer [monthly-profit-summary]]
    [scicloj.plotje.api :as pj]
    [tablecloth.api :as tc]))

monthly-profit-summary

(defn plot-monthly-profit-summary [fast slow] 
  (-> monthly-profit-summary
    (tc/select-rows (fn [row] (and (= (:slow row) slow)
                      (= (:fast row) fast))))
    (tc/order-by [:month])
    (pj/lay-bar :month :total_profit)
    (pj/options {:title (str "Monthly Profit Summary for Fast: " fast " Slow: " slow)})))

pairs


(plot-monthly-profit-summary 1 5)

#_(doseq [[fast slow] pairs]
    (println "Plotting for fast:" fast "slow:" slow)
  (plot-monthly-profit-summary fast slow))

(doall
  (for [[fast slow] pairs]
    (plot-monthly-profit-summary fast slow)))