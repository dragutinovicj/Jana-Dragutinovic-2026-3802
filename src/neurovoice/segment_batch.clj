(ns neurovoice.segment-batch
  (:require [neurovoice.core :as nv]
            [uncomplicate.neanderthal.native :as native]
            [uncomplicate.neanderthal.core :as n]
            [uncomplicate.commons.core :refer [with-release]]))

(def batch-size 16)

(defn analyze-batch [segments first-index segment-size]
  (with-release
    [matrix (native/dge segment-size (count segments))]

    (doseq [[column segment] (map-indexed vector segments)
            row (range segment-size)]
      (n/entry! matrix row column
                (double (get segment row 0.0))))

    (mapv
      (fn [column segment]
        (let [length (count segment)
              norm (n/nrm2 (n/col matrix column))
              energy (* norm norm)
              rms (if (pos? length)
                    (/ norm (Math/sqrt (double length)))
                    0.0)]

          {:segment-index (+ first-index column)
           :energy energy
           :rms rms}))

      (range (count segments))
      segments)))

(defn analyze-wav [path]
  (let [{:keys [samples sample-rate]}
        (nv/read-audio path)

        segment-size
        (max 1 (int (* sample-rate 0.1)))

        segments
        (nv/split-signal samples segment-size)

        results
        (->> (partition-all batch-size segments)
             (map-indexed
               (fn [batch-index batch]
                 (analyze-batch
                   (vec batch)
                   (* batch-index batch-size)
                   segment-size)))
             (mapcat identity)
             vec)]

    {:segments segments
     :results results}))


(defn -main [& args]
  (let [path (or (first args)
                 "resources/audio/healthy.wav")

        {:keys [segments results]}
        (analyze-wav path)

        expected
        (mapv nv/rms segments)

        differences
        (mapv
          (fn [old result]
            (Math/abs
              (- (double old) (:rms result))))
          expected results)

        max-error
        (reduce max 0.0 differences)]

    (println "===== Neanderthal segment batching =====")
    (println "Total segments:" (count segments))
    (println "Batch size:" batch-size)
    (println "Number of batches:"
             (int (Math/ceil
                    (/ (count segments)
                       (double batch-size)))))

    (println "First five results:"
             (vec (take 5 results)))

    (println "Maximum RMS difference:" max-error)

    (println "Results match:"
             (< max-error 1.0e-8))))