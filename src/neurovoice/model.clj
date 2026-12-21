(ns neurovoice.model
  (:require [uncomplicate.diamond.native]
            [uncomplicate.diamond.dnn :as dnn]
            [uncomplicate.diamond.tensor :as t]
            [uncomplicate.neanderthal.random :as random]
            [uncomplicate.neanderthal.native :refer [native-float]]
            [uncomplicate.commons.core :refer [with-release]]))

(def input-size 8)
(def hidden-size 8)
(def output-size 1)
(def batch-size 25 )

(defn create-architecture [architecture-name]
  (case architecture-name

    :linear
    [(dnn/dense [output-size] :logistic)]

    :baseline
    [(dnn/dense [hidden-size] :relu)
     (dnn/dense [output-size] :logistic)]

    :deep
    [(dnn/dense [16] :relu)
     (dnn/dense [8] :relu)
     (dnn/dense [output-size] :logistic)]

    (throw
      (IllegalArgumentException.
        (str "Unknown architecture: " architecture-name)))))

(defn create-network
  ([]
   (create-network :baseline nil))

  ([architecture-name]
   (create-network architecture-name nil))

  ([architecture-name seed]
  (let [architecture (create-architecture architecture-name)

        blueprint
        (dnn/network
          (t/desc [batch-size input-size] :float :nc)
          architecture)]

    (if (some? seed)
      (with-release [rng (random/rng-state native-float seed)]
                    (dnn/init! (blueprint :adam)
                               (dnn/xavier! rng))))

    (dnn/init! (blueprint :adam)))))

(defn -main [& _]
  (println "---- Creating neural network ----")

  (let [network (create-network)]
    (println network)))

