(ns tripple
  (:require
   [dev :refer [monthly-profit-summary]]
   [tablecloth.api :as tc]
  [datalevin.core :as d]))


; # Creating a in memory datalevin database
(def forx-schema
  {:slow {:db/unique :db.unique/identity}
   :fast {:db/unique :db.unique/identity}
   :month {:db/unique :db.unique/identity}
   :total_profit {}
   :trades_count {}})

(def conn
  (d/create-conn nil forx-schema {:kv-opts {:inmemory? true}}))

monthly-profit-summary

; ## converting ds to datlevin tripple

(defn normalize-ns
  [ns-name]
  (cond
    (keyword? ns-name) (name ns-name)
    (string? ns-name) ns-name
    :else (throw (ex-info "namespace must be a string or keyword"
                          {:namespace ns-name}))))


(defn namespaced-attr
  [ns-name column]
  (keyword ns-name (name column)))


(defn ds->datalevin-triple-input
  "Convert a Tablecloth dataset to Datalevin tx maps with namespaced keys.

   Inputs:
   1) ds: tablecloth datasource/dataset
   2) ns-name: namespace for output keys, e.g. :trade or \"trade\"

   Example output row:
   {:trade/slow 10 :trade/fast 5 :trade/month \"2025-01\"}"
  [ds ns-name]
  (let [ns-name (normalize-ns ns-name)]
    (->> (tc/rows ds :as-maps)
         (mapv (fn [row]
                 (reduce-kv (fn [acc k v]
                              (assoc acc (namespaced-attr ns-name k) v))
                            {}
                            row))))))


(defn ds->datalevin-triple-input-with-id
  "Same as ds->datalevin-triple-input, but adds a Datalevin temp id per row."
  [ds ns-name]
  (mapv (fn [entity]
          (assoc entity :db/id (d/tempid :db.part/user)))
        (ds->datalevin-triple-input ds ns-name)))

(def monthly-profit-summary-with-id
  (ds->datalevin-triple-input monthly-profit-summary :trade))