(ns neurovoice.segment-autocorrelation
  (:require [neurovoice.core :as nv]
            [uncomplicate.neanderthal.native :as native]
            [uncomplicate.neanderthal.core :as n]
            [uncomplicate.commons.core :refer [with-release]]))

(def batch-size 16)

(defn batch-autocorrelation [segments lag]
  (let [segments (vec segments)
        max-length (reduce max 0 (map count segments))]

    (with-release
      [matrix (native/dge max-length (count segments))]

      (doseq [[column segment] (map-indexed vector segments)
              row (range (count segment))]
        (n/entry! matrix row column
                  (double (nth segment row))))

      (mapv
        (fn [column-index segment]
          (let [length (- (count segment) lag)]

            (if (<= length 0)
              0.0

              (let [column (n/col matrix column-index)

                    first-part
                    (n/subvector column 0 length)

                    second-part
                    (n/subvector column lag length)

                    correlation
                    (n/dot first-part second-part)

                    first-energy
                    (n/dot first-part first-part)

                    second-energy
                    (n/dot second-part second-part)

                    denominator
                    (Math/sqrt (* first-energy second-energy))]

                (if (zero? denominator)
                  0.0
                  (/ correlation denominator))))))

        (range (count segments))
        segments))))


(defn measure-time [operation]
  (let [start (System/nanoTime)
        result (operation)
        duration-ms
        (/ (- (System/nanoTime) start) 1000000.0)]

    {:result result
     :duration-ms duration-ms}))


(defn -main [& args]
  (let [path (or (first args)
                 "resources/audio/healthy.wav")

        {:keys [samples sample-rate]}
        (nv/read-audio path)

        segment-size
        (max 1 (int (* sample-rate 0.1)))

        segments
        (vec (nv/split-signal samples segment-size))

        lag 80

        original
        (measure-time
          #(mapv
             (fn [segment]
               (nv/normalized-autocorrelation segment lag))
             segments))

        batched
        (measure-time
          #(vec
             (mapcat
               (fn [batch]
                 (batch-autocorrelation (vec batch) lag))
               (partition-all batch-size segments))))

        differences
        (map
          (fn [a b]
            (Math/abs (- (double a) (double b))))
          (:result original)
          (:result batched))

        max-difference
        (reduce max 0.0 differences)]

    (println "===== Neanderthal autocorrelation =====")
    (println "Segments:" (count segments))
    (println "Batch size:" batch-size)
    (println "Lag:" lag)

    (println "Original time:"
             (:duration-ms original) "ms")

    (println "Neanderthal time:"
             (:duration-ms batched) "ms")

    (println "Maximum difference:" max-difference)

    (println "Results match:"
             (< max-difference 1.0e-6))))


