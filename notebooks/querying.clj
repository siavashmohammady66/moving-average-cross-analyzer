(ns querying 
  (:require
    [datalevin.core :as d]
    [dev :refer [monthly-profit-summary]]
    [tablecloth.api :as tc]
    [tripple :refer [conn monthly-profit-summary-with-id]]))

monthly-profit-summary

monthly-profit-summary-with-id

(comment
  (d/transact! conn monthly-profit-summary-with-id)



  (d/q '[:find ?slow ?fast ?month ?total_profit ?trades_count
         :where
         [?e :trade/slow ?slow]
         [?e :trade/fast ?fast]
         [?e :trade/month ?month]
         [?e :trade/total_profit ?total_profit]
         [?e :trade/trades_count ?trades_count]]
       @conn)
  
  (d/q '[:find ?slow ?fast ?month ?total_profit ?trades_count
         :where
         [?e :trade/slow ?slow]
         [?e :trade/fast ?fast]
         [?e :trade/month ?month]
         [?e :trade/total_profit ?total_profit]
         [?e :trade/trades_count ?trades_count]]
       '[[1 :trade/slow 10]
         [1:trade/fast 5]]))


(d/q '[:find ?slow ?fast (sum ?profit) (avg ?profit) (count ?e)
       :where
       [?e :trade/slow ?slow]
       [?e :trade/fast ?fast]
       [?e :trade/total_profit ?profit]]
     @conn)

; # Some TableCloth to Datalog adapters & VisaVersa

(tc/dataset
 (seq 
  (d/q '[:find ?slow ?fast ?month ?total_profit ?trades_count
        :where
        [?e :trade/slow ?slow]
        [?e :trade/fast ?fast]
        [?e :trade/month ?month]
        [?e :trade/total_profit ?total_profit]
        [?e :trade/trades_count ?trades_count]]
      @conn)))