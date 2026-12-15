(ns neurovoice.model
  (:require [uncomplicate.diamond.native]
            [uncomplicate.diamond.dnn :as dnn]
            [uncomplicate.diamond.tensor :as t]))

(def input-size 8)
(def hidden-size 8)
(def output-size 1)
(def batch-size 25 )

(defn create-network []
  (let [architecture
        [(dnn/dense [hidden-size] :relu)
         (dnn/dense [output-size] :logistic)]

        blueprint
        (dnn/network
          (t/desc [batch-size input-size] :float :nc)
          architecture)]

    (dnn/init! (blueprint :adam))))

(defn -main [& _]
  (println "---- Creating neural network ----")

  (let [network (create-network)]
    (println network)))

