(ns dev
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]
    [demo :as demo]
    [tablecloth.api :as tc]
    [tech.v3.dataset :as ds]))


"test"

(type demo/until-trades)


(first demo/until-trades)


(defn pair->trade
  [[first-row second-row]]
  (println "here")
  (println first-row)
  (println second-row)
  (let [p1 (:price first-row)
        p2 (:price second-row)
        long? (:sign first-row)]
    {:start_datetime (:crossed_datetime first-row)
     :end_datetime (:crossed_datetime second-row)
     :slow (:slow first-row)
     :fast (:fast first-row)
     :profit (if long?
               (- p2 p1)
               (- p1 p2))}))


#_(pair->trade (first demo/until-trades))

#_(map demo/pair->trade demo/until-trades)

#_demo/until-trades


(defn prepare-crosses-dataset
  [input-ds]
  (-> input-ds
      (tc/add-column
        :sign
        (map pos?
             (map -
                  (:fma-price-next input-ds)
                  (:sma-price-next input-ds))))
      (tc/rename-columns
        {:datetime_next :crossed_datetime
         :p1next :price}) (tc/select-columns
                            [:crossed_datetime :price :sign :fast :slow])
      (tc/order-by
        :crossed_datetime)))


(prepare-crosses-dataset (first demo/crosses-list))

(def ds-collection (map demo/process-single-crosses-dataset demo/crosses-list))

(def merged (apply tc/concat-copying ds-collection))

merged


(defn month-key
  [dt]
  (when dt
    (let [s (str dt)]
      (subs s 0 (min 7 (count s))))))


(defn aggregate-profit-by-month-slow-fast
  [trades-ds]
  (-> trades-ds
      (tc/add-column :month (map month-key (:start_datetime trades-ds)))
      (tc/group-by [:month :slow :fast])
      (tc/aggregate {:total_profit (fn [group-ds]
                                     (reduce + 0.0 (:profit group-ds)))
                     :trades_count tc/row-count})
      (tc/order-by [:month :slow :fast])))


(def monthly-profit-summary (aggregate-profit-by-month-slow-fast merged))

monthly-profit-summary
