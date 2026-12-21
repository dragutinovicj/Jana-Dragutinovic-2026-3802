(ns neurovoice.test-evaluation
  (:require [clojure.java.io :as io]
            [neurovoice.model :as model]
            [neurovoice.training :as training]
            [neurovoice.checkpoint :as checkpoint]
            [uncomplicate.diamond.tensor :as t]
            [uncomplicate.commons.core :refer [with-release]]))


(def test-path
  "resources/output/preprocessed16k/test.edn")

(def model-path
  "resources/output/models/baseline-seed43.bin")

(def results-path
  "resources/output/final-test-baseline-seed43.edn")


(defn -main [& _]

  (when-not (.isFile (io/file test-path))
    (throw
      (ex-info "Test dataset does not exist."
               {:path test-path})))

  (when-not (.isFile (io/file model-path))
    (throw
      (ex-info "Saved model does not exist."
               {:path model-path})))

  (let [dataset (vec (training/load-dataset test-path))

        targets (mapv :target dataset)]

    (when (empty? dataset)
      (throw
        (ex-info "Test dataset is empty."
                 {:path test-path})))

    (println "\n===== NeuroVoice final test evaluation =====")
    (println "Architecture: baseline")
    (println "Seed: 43")
    (println "Test recordings:" (count dataset))

    (with-release
      [network (model/create-network :baseline)

       inputs (training/create-input-tensor dataset)

       outputs (t/tensor
                 [(count dataset) 1]
                 :float
                 :nc)]


      (checkpoint/load-network! network model-path)


      (let [predictions
            (training/predict
              network
              inputs
              outputs
              (count dataset))


            recording-bce
            (training/calculate-bce predictions targets)

            recording-mse
            (training/calculate-mse predictions targets)

            recording-matrix
            (training/confusion-matrix predictions targets)

            recording-metrics
            (training/calculate-metrics recording-matrix)


            subject-results
            (training/calculate-subject-predictions
              dataset predictions)

            subject-predictions
            (mapv :prediction subject-results)

            subject-targets
            (mapv :target subject-results)

            subject-matrix
            (training/confusion-matrix
              subject-predictions
              subject-targets)

            subject-metrics
            (training/calculate-metrics subject-matrix)


            anonymous-subject-results
            (mapv
              (fn [index result]
                {:subject-number (inc index)
                 :recordings (:recordings result)
                 :target (:target result)
                 :prediction (:prediction result)
                 :predicted-class
                 (if (>= (:prediction result) 0.5)
                   1.0
                   0.0)})
              (range)
              subject-results)


            report
            {:architecture :baseline
             :seed 43
             :model-path model-path

             :test-recordings (count dataset)
             :test-subjects (count subject-results)

             :recording-level
             {:bce recording-bce
              :mse recording-mse
              :confusion-matrix recording-matrix
              :metrics recording-metrics}

             :subject-level
             {:confusion-matrix subject-matrix
              :metrics subject-metrics
              :predictions anonymous-subject-results}}]


        (println "\n===== Recording-level test results =====")

        (println "Test BCE:" recording-bce)
        (println "Test MSE:" recording-mse)
        (println "Confusion matrix:" recording-matrix)

        (println "Accuracy:" (:accuracy recording-metrics))
        (println "Precision:" (:precision recording-metrics))
        (println "Recall:" (:recall recording-metrics))
        (println "Specificity:" (:specificity recording-metrics))
        (println "F1-score:"
                 (or (:f1 recording-metrics)
                     (:f1-score recording-metrics)))


        (println "\n===== Subject-level test results =====")

        (println "Subjects:" (count subject-results))
        (println "Confusion matrix:" subject-matrix)

        (doseq [{:keys [subject-number
                        recordings
                        target
                        prediction
                        predicted-class]}
                anonymous-subject-results]

          (println
            "Subject:" subject-number
            "| Recordings:" recordings
            "| Actual:" target
            "| Mean prediction:" prediction
            "| Predicted:" predicted-class))

        (println "\n===== Subject-level metrics =====")

        (println "Accuracy:" (:accuracy subject-metrics))
        (println "Precision:" (:precision subject-metrics))
        (println "Recall:" (:recall subject-metrics))
        (println "Specificity:" (:specificity subject-metrics))
        (println "F1-score:"
                 (or (:f1 subject-metrics)
                     (:f1-score subject-metrics)))

        (io/make-parents results-path)

        (spit results-path (pr-str report))

        (println "\nFinal test results saved to:" results-path)
        (println "===== Evaluation completed =====")))))
