(ns functions
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]
    [tablecloth.api :as tc]
    [tech.v3.dataset :as ds])
  (:import
    (java.time
      LocalDate
      LocalDateTime
      LocalTime
      ZoneId)
    (java.time.format
      DateTimeFormatter)))


;; # Base functions

(def date-fmt (DateTimeFormatter/ofPattern "yyyyMMdd"))
(def time-fmt (DateTimeFormatter/ofPattern "HHmmss"))
(def dt-fmt   (DateTimeFormatter/ofPattern "yyyyMMdd HHmmss"))


(defn parse-date
  [s]
  (LocalDate/parse s date-fmt))


(defn parse-time
  [s]
  (LocalTime/parse s time-fmt))


(defn parse-datetime
  [date-s time-s]
  (LocalDateTime/parse (str date-s " " time-s) dt-fmt))


(defn floor-to-hour
  [dt]
  (-> dt
      (.withMinute 0)
      (.withSecond 0)
      (.withNano 0)))


(def periods [1 2 3 4 5 7 10 15 20 25 30 40 50 75 100 150 200 300 400 500])


(def pairs
  (for [x periods
        y periods
        :when (< x y)]
    [x y]))


(defn month-key
  [dt]
  (when dt
    (let [s (str dt)]
      (subs s 0 (min 7 (count s))))))


(defn save-dataset-as-edn!
  [dataset path]
  (let [rows (vec (tc/rows dataset :as-maps))]
    (spit path (pr-str rows))
    path))


(defn avg
  [numbers]
  (if (seq numbers)
    (/ (reduce + numbers) (count numbers))
    0))


(defn state
  [number average std_dev]
  (cond
    (> number (+ average std_dev)) :best
    (> number average) :good

    (< number (- average std_dev)) :worst
    (< number average) :bad
    :else :neutral))


(defn sliding-row-windows
  [ds k]
  (->> (tc/rows ds :as-maps)   ; sequence of row maps
       (partition k 1)         ; sliding windows
       #_(mapv tc/dataset)))


(defn sliding-row-windows-2
  [ds]
  (sliding-row-windows ds 2))


;; (sliding-row-windows ds5 2)

(defn pair->trade
  [[first-row second-row]]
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


(defn trades
  [input-ds]
  (tc/dataset
    (map pair->trade input-ds)))


(defn prepare-crosses-dataset
  [input-ds]
  (tc/order-by
    (tc/select-columns
      (tc/rename-columns
        (tc/add-column
          input-ds
          :sign
          (map pos?
               (map -
                    (:fma-price-next input-ds)
                    (:sma-price-next input-ds))))
        {:datetime_next :crossed_datetime
         :p1next :price})
      [:crossed_datetime :price :sign :fast :slow :p1next])
    :crossed_datetime))


(defn process-single-crosses-dataset
  [input-ds]
  (-> input-ds
      (prepare-crosses-dataset)
      (sliding-row-windows-2)
      #_first
      (trades)))


;; # Main function

(defn process-store-result
  [file-name year]
  (let [raw-data
        (with-open [rdr (io/reader (str "notebooks/data/DAT_ASCII_" file-name "_M1_" year ".csv"))]
          (map
            (fn [row]
              (let [[date time] (str/split (first row) #" ")]
                [(parse-datetime date time)
                 (parse-double (nth row 1))
                 (parse-double (nth row 2))
                 (parse-double (nth row 3))
                 (parse-double (nth row 4))
                 (parse-double (nth row 5))]))
            (map #(str/split % #";")
                 (into [] (line-seq rdr)))))
        m1-ds
        (tc/dataset raw-data
                    {:column-names [:datetime :open :high :low :close :volume]})
        h1-ds
        (-> m1-ds
            (tc/order-by :datetime)
            (tc/map-columns :h1-time [:datetime] floor-to-hour)
            (tc/group-by [:h1-time])
            (tc/aggregate {:open  #(first (:open %))
                           :high  #(apply max (:high %))
                           :low   #(apply min (:low %))
                           :close #(last (:close %))
                           :rows  #(ds/row-count %)})
            (tc/order-by :h1-time)
            (tc/rename-columns {:h1-time :datetime})
            (tc/select-columns [:datetime :open :high :low :close]))
        sma-ds  (fn [period]
                  (let [period (long period)]
                    (when (<= period 0)
                      (throw (ex-info "period must be > 0" {:period period})))
                    (let [rows (vec (tc/rows h1-ds :as-maps))
                          n (count rows)
                          out (for [i (range (dec period) n)]
                                (let [window (subvec rows (- (inc i) period) (inc i))
                                      avg (/ (reduce + (map :close window)) period)]
                                  {:datetime (:datetime (rows i))
                                   :period period
                                   :price (double avg)}))]
                      (-> (tc/dataset out)
                          (tc/select-columns [:datetime :period :price])))))
        sma-1-300-ds
        (let [rows (->> periods
                        (mapcat #(tc/rows (sma-ds %) :as-maps))
                        distinct)]
          (-> (tc/dataset rows)
              (tc/order-by [:period :datetime])
              (tc/select-columns [:datetime :period :price])))
        sma-wide-ds (fn [sma-dataset max-period]
                      (let [max-period (long max-period)
                            p-cols (mapv #(keyword (str "p" %)) periods)
                            cols (into [:datetime] p-cols)
                            empty-row (zipmap cols (repeat nil))
                            rows (tc/rows sma-dataset :as-maps)
                            by-datetime
                            (reduce (fn [acc {:keys [datetime period price]}]
                                      (if (and (<= 1 period) (<= period max-period))
                                        (update acc datetime
                                                (fnil assoc (assoc empty-row :datetime datetime))
                                                (keyword (str "p" period))
                                                (double price))
                                        acc))
                                    {}
                                    rows)
                            out (->> by-datetime vals (sort-by :datetime))]
                        (-> (tc/dataset out)
                            (tc/select-columns cols))))
        sma-wide-300-ds
        (sma-wide-ds sma-1-300-ds (apply max periods))
        sma-wide-300-p300-not-null-ds
        (-> (tc/rows sma-wide-300-ds :as-maps)
            (->> (remove #(nil? (:p500 %))))
            (tc/dataset)
            (tc/order-by :datetime))
        with-next-row-ds
        (fn [wide-ds max-period]
          (let [max-period (long max-period)
                cols (vec (concat [:datetime :datetime_next]
                                  (mapcat (fn [i]
                                            [(keyword (str "p" i))
                                             (keyword (str "p" i "next"))])
                                          (range 1 (inc max-period)))))
                rows (vec (tc/rows wide-ds :as-maps))
                out (mapv (fn [curr nxt]
                            (reduce (fn [acc i]
                                      (assoc acc
                                             (keyword (str "p" i))
                                             (get curr (keyword (str "p" i)))
                                             (keyword (str "p" i "next"))
                                             (get nxt (keyword (str "p" i)))))
                                    {:datetime (:datetime curr)
                                     :datetime_next (:datetime nxt)}
                                    periods))
                          rows
                          (rest rows))]
            (-> (tc/dataset out)
                (tc/select-columns cols)
                (tc/order-by :datetime))))
        sma-wide-300-with-next-row-ds
        (with-next-row-ds sma-wide-300-p300-not-null-ds 500)
        get-pairs-dataset       (fn [pairs]
                                  (let
                                    [[fma sma] pairs
                                     fma-key (keyword (str "p" fma))
                                     fma-next-key (keyword (str "p" fma "next"))
                                     sma-key (keyword (str "p" sma))
                                     sma-next-key (keyword (str "p" sma "next"))
                                     ds (tc/select-columns
                                          sma-wide-300-with-next-row-ds
                                          [:datetime :datetime_next
                                           :p1 :p1next
                                           fma-key fma-next-key
                                           sma-key sma-next-key])
                                     ds1 (tc/add-columns ds {:fast fma :slow sma})
                                     ds2 (tc/rename-columns
                                           ds1
                                           {fma-key :fma-price
                                            fma-next-key :fma-price-next
                                            sma-key :sma-price
                                            sma-next-key :sma-price-next})
                                     ds3 (if (= fma 1)
                                           (tc/add-columns
                                             ds2
                                             {:p1 (:fma-price ds2)
                                              :p1next (:fma-price-next ds2)})
                                           ds2)
                                     crossed (tc/add-column
                                               ds3 :crossed?
                                               (map neg?
                                                    (map *
                                                         (map - (:fma-price ds3) (:sma-price ds3))
                                                         (map - (:fma-price-next ds3) (:sma-price-next ds3)))))]
                                    ;; filter crossed = true
                                    (-> crossed
                                        (tc/select-rows :crossed?)
                                        (tc/order-by :datetime))))
        prepare-crosses-dataset (fn [input-ds]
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
        crosses-list
        (map get-pairs-dataset pairs)
        ds-collection (map process-single-crosses-dataset crosses-list)
        merged (apply tc/concat-copying ds-collection)
        aggregate-profit-by-month-slow-fast (fn [trades-ds]
                                              (-> trades-ds
                                                  (tc/add-column :month (map month-key (:start_datetime trades-ds)))
                                                  (tc/group-by [:month :slow :fast])
                                                  (tc/aggregate {:total_profit (fn [group-ds]
                                                                                 (reduce + 0.0 (:profit group-ds)))
                                                                 :trades_count tc/row-count})
                                                  (tc/order-by [:month :slow :fast])))
        monthly-profit-summary (aggregate-profit-by-month-slow-fast merged)
        aggregate-profit-by-month-slow-fast (fn [trades-ds]
                                              (-> trades-ds
                                                  (tc/group-by [:slow :fast])
                                                  (tc/aggregate {:total_profit (fn [group-ds]
                                                                                 (reduce + 0.0 (:total_profit group-ds)))
                                                                 :trades_count (fn [group-ds]
                                                                                 (reduce + 0.0 (:trades_count group-ds)))})
                                                  (tc/order-by [:slow :fast])))
        agg-profit
        (aggregate-profit-by-month-slow-fast monthly-profit-summary)
        average (avg (:total_profit agg-profit))
        std_dev (Math/sqrt (/ (reduce + (map #(Math/pow (- % average) 2) (:total_profit agg-profit))) (count (:total_profit agg-profit))))
        state_fn (fn [number] (state number average std_dev))
        clustering-result
        (-> agg-profit
            ;; make :x :fast :y :slow :z :total_profit
            (tc/add-columns {:log-fast (map Math/log  (:fast agg-profit))
                             :log-slow (map Math/log  (:slow agg-profit))
                             :ratio (map / (:slow agg-profit) (:fast agg-profit))
                             :positive (map state_fn (:total_profit agg-profit))})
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
            (tc/add-column :pair file-name)
            (tc/add-column :year year)
            (tc/order-by [:profit-per-trade]))]
    (save-dataset-as-edn! clustering-result (str "notebooks/data/" file-name "-" year "-result.edn"))))


; # Calculating Results

(def currency-pairs ["EURUSD" "GBPUSD" "USDJPY" "AUDUSD" "USDCAD" "USDHKD" "NZDUSD"])

#_(doseq [pair currency-pairs]
  (println "Processing pair:" pair)
  (process-store-result pair "2025"))