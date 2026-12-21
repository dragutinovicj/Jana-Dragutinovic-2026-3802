(ns neurovoice.training
  (:require [clojure.edn :as edn]
            [neurovoice.model :as model]
            [neurovoice.checkpoint :as checkpoint]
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

(defn calculate-subject-predictions [dataset predictions]
  (when (not= (count dataset) (count predictions))
    (throw
      (IllegalArgumentException.
        "Dataset and predictions must have the sime size")))

  (let [recordings
        (mapv
          (fn [recording prediction]
            (assoc recording :prediction prediction))
          dataset
          predictions)

        grouped (group-by :subject-id recordings)]

    (mapv
      (fn [[subject-id subject-recordings]]
        (let [targets (distinct (map :target subject-recordings))

             _ (when (not= 1 (count targets))
                (throw
                  (IllegalArgumentException.
                    (str "Inconsistent labels for subject:"
                         subject-id))))

              average-prediction
              (/ (reduce + (map :prediction subject-recordings))
                 (count subject-recordings))]

          {:subject-id subject-id
           :prediction average-prediction
           :target     (first targets)
           :recordings (count subject-recordings)}))

      (sort-by key grouped))))

(defn save-training-history-csv [path history]
  (let [header "epoch,training_bce,validation_bce\n"

        rows (map
               (fn [{:keys [epoch training-bce validation-bce]}]
                 (str epoch ","
                      training-bce ","
                      validation-bce "\n"))
               history)]

    (spit path
          (str header (apply str rows)))))

(defn save-experiment-results
  [path architecture seed
   recording-metrics recording-matrix
   subject-metrics subject-matrix
   validation-bce subject-results]

  (let [results
        {:architecture architecture
         :seed seed

         :validation-bce validation-bce

         :recording-level
         {:metrics recording-metrics
          :confusion-matrix recording-matrix}

         :subject-level
         {:metrics subject-metrics
          :confusion-matrix subject-matrix
          :predictions subject-results}}]

    (spit path (pr-str results))

    (println "Experiment results saved to:" path)))

(defn shuffle-with-seed [dataset seed]
  (let [items (java.util.ArrayList. dataset)
        rng (java.util.Random. (long seed))]

    (java.util.Collections/shuffle items rng)

    (vec items)))

(defn -main [& args]
  (println "===== NeuroVoice training =====")

  (let [architecture-name
        (keyword (or (first args) "baseline"))

        seed
        (Long/parseLong (or (second args) "42"))

        train (shuffle-with-seed
                (load-dataset train-path)
                seed)
        validation (vec (load-dataset validation-path))

        max-epochs 200
        patience 10
        min-delta 0.0001

        train-targets (mapv :target train)
        validation-targets (mapv :target validation)

        history (atom [])

        history-id (System/currentTimeMillis)
        history-path (str "resources/output/training-history-"
                          (name architecture-name)
                          "-"
                          history-id
                          ".edn")

        csv-path (str "resources/output/training-history-"
                      (name architecture-name)
                      "-"
                      history-id
                      ".csv")]

    (println "Architecture:" architecture-name)
    (println "Random seed:" seed)
    (println "Training recordings: " (count train))
    (println "Validation recordings:" (count validation))
    (println "Batch size: " model/batch-size)


    (with-release [inputs (create-input-tensor train)
                   targets (create-target-tensor train)

                   train-predictions (t/tensor [(count train) 1]
                                               :float
                                               :nc)

                   validation-inputs (create-input-tensor validation)
                   validation-predictions (t/tensor [(count validation) 1]
                                                    :float
                                                    :nc)

                   network (model/create-network architecture-name seed)
                   best-network (model/create-network architecture-name)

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

                  (let [training-predictions (predict
                                               network
                                               inputs
                                               train-predictions
                                               (count train))

                        training-loss (calculate-bce
                                        training-predictions
                                        train-targets)

                        predictions (predict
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
                             "Training BCE:" training-loss
                             "Validation BCE: " validation-loss
                            )

                    (swap! history conj
                           {:epoch epoch
                            :training-bce training-loss
                            :validation-bce validation-loss})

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

                  (spit history-path (pr-str @history))

                  (save-training-history-csv csv-path @history)

                  (println "EDN history saved to:" history-path)
                  (println "CSV history saved to:" csv-path)


                  (n/transfer! best-network network)

                  (checkpoint/save-network!
                    network
                    (str "resources/output/models/"
                         (name architecture-name)
                         "-seed"
                         seed
                         ".bin"))

                  (println "==== NeuroVoice validation ====")


                  (let [predictions (predict
                                      network
                                      validation-inputs
                                      validation-predictions
                                      (count validation))

                        matrix (confusion-matrix predictions validation-targets)

                        metrics (calculate-metrics matrix)

                        validation-loss (calculate-mse predictions validation-targets)

                        validation-bce (calculate-bce predictions validation-targets)

                        subject-results
                        (calculate-subject-predictions validation predictions)

                        subject-predictions
                        (mapv :prediction subject-results)

                        subject-targets
                        (mapv :target subject-results)

                        subject-matrix
                        (confusion-matrix subject-predictions subject-targets)

                        subject-metrics
                        (calculate-metrics subject-matrix)]

                    (save-experiment-results

                      (str "resources/output/experiment-results-"
                           (name architecture-name)
                           "-"
                           history-id
                           ".edn")

                      architecture-name
                      seed
                      metrics
                      matrix
                      subject-metrics
                      subject-matrix
                      validation-bce
                      subject-results)


                    (println "Validation MSE:" validation-loss)
                    (println "Validation BCE:" validation-bce)
                    (println "Confusion matrix:" matrix)

                    (println "===== Validation metrics =====")
                    (println "Accuracy:" (:accuracy metrics))
                    (println "Precision:" (:precision metrics))
                    (println "Recall:" (:recall metrics))
                    (println "Specificity:" (:specificity metrics))

                  (println "F1-score:"  (:f1 metrics))



                    (println)
                    (println "===== Subject-level validation =====")

                    (println "Subjects:" (count subject-results))
                    (println "Confusion matrix:" subject-matrix)

                    (doseq [{:keys [subject-id prediction target recordings]}
                            subject-results]

                      (println
                        "Subject:" subject-id
                        "| Recordings:" recordings
                        "| Actual:" target
                        "| Mean prediction:" prediction
                        "| Predicted:" (if (>= prediction 0.5) 1.0 0.0)))

                    (println "Accuracy:" (:accuracy subject-metrics))
                    (println "Precision:" (:precision subject-metrics))
                    (println "Recall:" (:recall subject-metrics))
                    (println "Specificity:" (:specificity subject-metrics))
                    (println "F1-score:" (:f1 subject-metrics))))))


