(ns neurovoice.training
  (:require [clojure.edn :as edn]
            [neurovoice.model :as model]
            [uncomplicate.diamond.tensor :as t]
            [uncomplicate.diamond.dnn :as dnn]
            [uncomplicate.neanderthal.core :as n]
            [uncomplicate.commons.core :refer [with-release]]))

(def train-path
  "resources/output/preprocessed16k/train.edn")

(def validation-path
  "resources/output/preprocessed16k/validation.edn")

(defn load-dataset [path]
  (edn/read-string (slurp path)))

(defn create-batches [dataset batch-size]
  (partition-all batch-size (shuffle dataset)))

(defn create-input-tensor [batch]
  (let [inputs (t/tensor [(count batch) 8] :float :nc)
        values (mapcat :inputs batch)]
    (n/transfer! values inputs)
    inputs))


(defn create-target-tensor [batch]
  (let [targets (t/tensor [(count batch) 1] :float :nc)
        values (map :target batch)]
    (n/transfer! values targets)
    targets))

(defn calculate-accuracy [predictions targets]
  (let [predicted-classes (map #(if (>= % 0.5) 1.0 0.0)
                               predictions)

        correct (count

                  ( filter true?
                           (map = predicted-classes targets)))]
    (/ (double correct) (count targets))))

(defn confusion-matrix [predictions targets]
  (reduce
    (fn [result [prediction target]]
      (let [predicted (if (>= prediction 0.5) 1.0 0.0)]
        (cond
          (and (= predicted 1.0) (= target 1.0))
          (update result :tp inc)

          (and (= predicted 0.0) (= target 0.0))
          (update result :tn inc)

          (and (= predicted 1.0) (= target 0.0))
          (update result :fp inc)

          :else
          (update result :fn inc))))
    {:tp 0 :tn 0 :fp 0 :fn 0}
    (map vector predictions targets)))

(defn safe-divide [numerator denominator]
  (if (zero? denominator)
    0.0
    (/ (double numerator) denominator)))

(defn calculate-metrics [matrix]
  (let [{:keys [tp tn fp fn]} matrix

        accuracy (safe-divide
                   (+ tp tn)
                   (+ tp tn fp fn))

        precision (safe-divide
                    tp
                    (+ tp fp))

        recall (safe-divide
                 tp
                 (+ tp fn))

        specificity (safe-divide
                      tn
                      (+ tn fp))

        f1 (safe-divide
             (* 2 precision recall)
             (+ precision recall))]

    {:accuracy accuracy
     :precision precision
     :recall recall
     :specificity specificity
     :f1 f1
     }))

(defn calculate-mse [predictions targets]
  (let [errors (map (fn [prediction target]
                      (let [difference (- prediction target)]
                        (* difference difference)))
                    predictions
                    targets)]
    (/ (reduce + errors)
       (count targets))))

(defn calculate-bce [predictions targets]
  (let [epsilon 1.0e-7
        losses (map (fn [prediction target]
                      (let [p (-> prediction
                                  (max epsilon)
                                  (min (- 1.0 epsilon)))]
                        (- (+ (* target (Math/log p))
                              (* (- 1.0 target)
                                 (Math/log (- 1.0 p)))))))
                    predictions
                    targets)]
    (/ (reduce + losses)
       (count targets))))

(defn predict [network inputs predictions count-recordings]
  (dnn/infer! network inputs predictions)

  (let [prediction-array (float-array count-recordings)]
    (n/transfer! predictions prediction-array)
    (vec prediction-array)))


(defn -main [& _]
  (println "===== NeuroVoice training =====")

  (let [train (vec (shuffle (load-dataset train-path)))
        validation (vec (load-dataset validation-path))

        max-epochs 200
        patience 10
        min-delta 0.0001

        validation-targets (mapv :target validation)]


    (println "Training recordings: " (count train))
    (println "Validation recordings:" (count validation))
    (println "Batch size: " model/batch-size)


    (with-release [inputs (create-input-tensor train)
                   targets (create-target-tensor train)

                   validation-inputs (create-input-tensor validation)
                   validation-predictions (t/tensor [(count validation) 1]
                                                    :float
                                                    :nc)

                   network (model/create-network)
                   best-network (model/create-network)

                   cost (dnn/cost network :crossentropy)]


                  (println "Start training")

                  (loop [epoch 1
                         best-loss Double/POSITIVE_INFINITY
                         best-epoch 0
                         wait 0]

                    (if  (<= epoch max-epochs)

                (do
                  (dnn/train!
                    network
                    inputs
                    targets
                    cost
                    1
                    [0.001 0.0 0.9 0.999 1.0e-6])

                  (let [predictions (predict
                                      network
                                      validation-inputs
                                      validation-predictions
                                      (count validation))

                        validation-loss (calculate-bce
                                          predictions
                                          validation-targets)

                        improved? (< validation-loss
                                     (- best-loss min-delta))

                        new-best-loss (if improved?
                                        validation-loss
                                        best-loss)

                        new-best-epoch (if improved?
                                         epoch
                                         best-epoch)

                        new-wait (if improved?
                                   0
                                   (inc wait))
                        ]

                    (println "Epoch: " epoch
                             "Validation loss: " validation-loss
                            )

                    (when improved?
                      (n/transfer! network best-network)

                      (println "New best model!"))

                    (if (>= new-wait patience)

                      (do

                        (println "Early stoping triggered")
                        (println "Best epoch: " new-best-epoch)
                        (println "Best validation loss:" new-best-loss))

                      (recur (inc epoch)
                             new-best-loss
                             new-best-epoch
                             new-wait))))

                    (println "Maximum epochs reached.")))

                  (n/transfer! best-network network)

                  (println "==== NeuroVoice validation ====")


                  (let [predictions (predict
                                      network
                                      validation-inputs
                                      validation-predictions
                                      (count validation))

                        matrix (confusion-matrix predictions validation-targets)

                        metrics (calculate-metrics matrix)

                        validation-loss (calculate-mse predictions validation-targets)

                        validation-bce (calculate-bce predictions validation-targets)]


                    (println "Validation MSE:" validation-loss)
                    (println "Validation BCE:" validation-bce)
                    (println "Confusion matrix:" matrix)

                    (println "===== Validation metrics =====")
                    (println "Accuracy:" (:accuracy metrics))
                    (println "Precision:" (:precision metrics))
                    (println "Recall:" (:recall metrics))
                    (println "Specificity:" (:specificity metrics))

                  (println "F1-score:"  (:f1 metrics))))))


