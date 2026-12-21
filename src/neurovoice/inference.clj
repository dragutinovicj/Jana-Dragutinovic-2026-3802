(ns neurovoice.inference
  (:require [clojure.edn :as edn]
            [neurovoice.model :as model]
            [neurovoice.training :as training]
            [neurovoice.checkpoint :as checkpoint]
            [uncomplicate.diamond.tensor :as t]
            [uncomplicate.commons.core :refer [with-release]]))

(def model-path
  "resources/output/models/baseline-seed43.bin")

(def results-path
  "resources/output/experiment-results-baseline-1797866780498.edn")


(defn verify-subject-predictions [actual expected]
  (let [expected-map
        (into {}
              (map (juxt :subject-id :prediction) expected))]

    (and
      (= (count actual) (count expected-map))

      (every?
        (fn [{:keys [subject-id prediction]}]
          (let [expected-value (get expected-map subject-id)]

            (and
              (number? expected-value)
              (< (Math/abs
                   (- (double prediction)
                      (double expected-value)))
                 1.0e-5))))

        actual))))


(defn -main [& _]
  (let [dataset
        (vec (training/load-dataset training/validation-path))

        targets
        (mapv :target dataset)

        expected-results
        (edn/read-string (slurp results-path))]

    (with-release
      [network (model/create-network :baseline)

       inputs (training/create-input-tensor dataset)

       outputs (t/tensor [(count dataset) 1] :float :nc)]

      (checkpoint/load-network! network model-path)

      (let [predictions
            (training/predict
              network inputs outputs (count dataset))

            validation-bce
            (training/calculate-bce predictions targets)

            recording-matrix
            (training/confusion-matrix predictions targets)

            recording-metrics
            (training/calculate-metrics recording-matrix)

            subject-results
            (training/calculate-subject-predictions
              dataset predictions)

            subject-matrix
            (training/confusion-matrix
              (mapv :prediction subject-results)
              (mapv :target subject-results))

            subject-metrics
            (training/calculate-metrics subject-matrix)

            bce-match?
            (< (Math/abs
                 (- validation-bce
                    (:validation-bce expected-results)))
               1.0e-5)

            matrices-match?
            (and
              (= recording-matrix
                 (get-in expected-results
                         [:recording-level :confusion-matrix]))

              (= subject-matrix
                 (get-in expected-results
                         [:subject-level :confusion-matrix])))

            predictions-match?
            (verify-subject-predictions
              subject-results
              (get-in expected-results
                      [:subject-level :predictions]))]

        (println "\n===== Loaded model validation =====")
        (println "Validation BCE:" validation-bce)
        (println "Recording accuracy:"
                 (:accuracy recording-metrics))
        (println "Recording confusion matrix:" recording-matrix)

        (println "\n===== Subject-level validation =====")
        (println "Subjects:" (count subject-results))
        (println "Subject accuracy:"
                 (:accuracy subject-metrics))
        (println "Subject confusion matrix:" subject-matrix)

        (println "\n===== Checkpoint verification =====")
        (println "BCE matches:" bce-match?)
        (println "Confusion matrices match:" matrices-match?)
        (println "Subject predictions match:" predictions-match?)

        (if (and bce-match? matrices-match? predictions-match?)
          (println "Checkpoint verification passed!")
          (throw
            (ex-info "Checkpoint verification failed."
                     {:bce-match bce-match?
                      :matrices-match matrices-match?
                      :predictions-match predictions-match?})))))))