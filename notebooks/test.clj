(ns test
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]
    [tablecloth.api :as tc]
    [tech.v3.dataset :as ds]))


;; generate empty dataset with columns :A :B :C with some randome number & three rows
(def ds
  (-> (tc/dataset {:A (repeatedly 3 #(rand-int 100))
                   :B (repeatedly 3 #(rand-int 100))
                   :C (repeatedly 3 #(rand-int 100))})))


ds


;; give me operation to add a new column :D which is the sum of :A and :B
(def ds2
  (tc/add-column ds :D (map + (:A ds) (:B ds) (:C ds))))


ds2


;; give me operation to add a new column :E which is the summation of :A and :B minus :C
(def ds3
  (tc/add-column ds2 :E (map - (map + (:A ds) (:B ds)) (:C ds))))


ds3


;; rename column :A to :X
(def ds4
  (tc/rename-columns ds3 {:A :X :B :Y}))


ds4
