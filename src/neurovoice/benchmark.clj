(ns neurovoice.benchmark
  (:require [clojure.java.io :as io]
            [neurovoice.core :as nv]
            [neurovoice.batch :as batch]))


(defn measure-time [label operation]
  (let [start (System/nanoTime)

        result (operation)

        end (System/nanoTime)

        duration-ms
        (/ (- end start) 1000000.0)]

    (printf "%-28s %.3f ms%n"
            label duration-ms)

    result))


(defn benchmark-file [path snapshot-path]

  (let [{:keys [samples sample-rate]}
        (measure-time
          "Read WAV"
          #(nv/read-audio path))

        segment-size
        (max 1 (int (* sample-rate 0.1)))]

    (println "Samples:" (count samples))
    (println "Sample rate:" sample-rate)

    (measure-time
      "Basic signal analysis"
      #(nv/analyze-signal samples))

    (measure-time
      "Signal segmentation"
      #(nv/split-signal samples segment-size))

    (measure-time
      "F0 analysis"
      #(nv/analyze-f0-segments
         samples sample-rate segment-size))

    (measure-time
      "Cycle analysis"
      #(nv/analyze-cycle-segments
         samples sample-rate segment-size))

    (let [features
          (measure-time
            "Complete feature extraction"
            #(batch/extract-features path))]

      (when snapshot-path
        (io/make-parents snapshot-path)
        (spit snapshot-path (pr-str features)))

      features)))


(defn -main [& args]

  (let [path
        (or (first args)
            "resources/audio/healthy.wav")

        snapshot-path
        (second args)]

    (when-not (.isFile (io/file path))
      (throw
        (ex-info "WAV file does not exist."
                 {:path path})))

    (println "\n===== NeuroVoice performance benchmark =====")
    (println "File:" path)

    (dotimes [run 3]

      (println "\nRun:" (inc run))

      (benchmark-file path snapshot-path))

    (println "\nBenchmark completed.")))