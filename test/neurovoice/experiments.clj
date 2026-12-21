(ns neurovoice.experiments
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def architectures ["linear" "baseline" "deep"])

(def seeds [42 43 44 45 46])

(def metrics
  [[:validation-bce nil :validation-bce]

   [:recording-accuracy :recording-level :accuracy]
   [:recording-precision :recording-level :precision]
   [:recording-recall :recording-level :recall]
   [:recording-specificity :recording-level :specificity]
   [:recording-f1 :recording-level :f1]

   [:subject-accuracy :subject-level :accuracy]
   [:subject-precision :subject-level :precision]
   [:subject-recall :subject-level :recall]
   [:subject-specificity :subject-level :specificity]
   [:subject-f1 :subject-level :f1]])

(defn latest-run-dir []
  (let [root (io/file "resources/output/subject_experiments")

        directories
        (when (.isDirectory root)
          (filter #(.isDirectory %) (.listFiles root)))]

    (or (last (sort-by #(.getName %) directories))

        (throw
          (ex-info "No experiment directory found."
                   {:directory (.getPath root)})))))


(defn read-run [run-dir architecture seed]
  (let [log-file
        (io/file run-dir
                 (str architecture "-seed" seed ".log"))]

    (when-not (.isFile log-file)
      (throw
        (ex-info "Log file does not exist."
                 {:file (.getPath log-file)})))

    (let [log-text (slurp log-file)

          result-path
          (second
            (re-find
              #"(?m)^Experiment results saved to:[ \t]*(.+)$"
              log-text))]

      (when-not result-path
        (throw
          (ex-info "Training has not saved a result yet."
                   {:file (.getPath log-file)})))

      (let [result-file
            (io/file (str/trim result-path))]

        (when-not (.isFile result-file)
          (throw
            (ex-info "Result EDN file does not exist."
                     {:file (.getPath result-file)})))

        (let [result
              (edn/read-string (slurp result-file))]

          (when-not (= (keyword architecture)
                       (:architecture result))
            (throw
              (ex-info "Architecture does not match the log file."
                       {})))

          (when-not (= seed (:seed result))
            (throw
              (ex-info "Seed does not match the log file."
                       {})))

          (when-not
            (seq (get-in result
                         [:subject-level :predictions]))
            (throw
              (ex-info "Subject predictions are missing."
                       {})))

          {:architecture architecture
           :seed seed
           :result result})))))


(defn metric-value [result level metric]
  (if (= metric :validation-bce)

    (:validation-bce result)

    (let [values (get-in result [level :metrics])]

      (if (= metric :f1)
        (or (:f1 values)
            (:f1-score values))

        (get values metric)))))


(defn summarize [values]
  (let [values (mapv double values)

        count-values (count values)

        average
        (/ (reduce + values) count-values)

        deviations
        (map (fn [value]
               (let [difference (- value average)]
                 (* difference difference)))
             values)

        standard-deviation
        (when (> count-values 1)
          (Math/sqrt
            (/ (reduce + deviations)
               (dec count-values))))]

    {:mean average
     :std standard-deviation}))


(defn create-summary [runs]
  (vec
    (for [architecture architectures

          :let [architecture-runs
                (filter
                  #(= architecture (:architecture %))
                  runs)]

          :when (seq architecture-runs)

          [metric-name level metric-key] metrics]

      (let [values
            (mapv
              #(metric-value
                 (:result %)
                 level
                 metric-key)
              architecture-runs)]

        (when-not (every? number? values)
          (throw
            (ex-info
              "A metric is missing from the results."
              {:architecture architecture
               :metric metric-name
               :values values})))

        (merge
          {:architecture architecture
           :runs (count architecture-runs)
           :metric (name metric-name)}

          (summarize values))))))

(defn best-run [runs architecture]
  (->> runs
       (filter #(= architecture (:architecture %)))
       (sort-by #(get-in % [:result :validation-bce]))
       first))

(defn -main [& [directory]]
  (let [run-dir
        (if directory
          (io/file directory)
          (latest-run-dir))]

    (when-not (.isDirectory run-dir)
      (throw
        (ex-info
          "Experiment directory does not exist."
          {:directory (.getPath run-dir)})))

    (println "Experiment directory:" (.getPath run-dir))

    (let [runs
          (vec
            (remove nil?
                    (for [architecture architectures
                          seed seeds]

                      (try
                        (read-run run-dir architecture seed)

                        (catch Exception exception
                          (println
                            "Skipped:"
                            architecture
                            "seed"
                            seed
                            "-"
                            (.getMessage exception))
                          nil)))))]

      (when (empty? runs)
        (throw
          (ex-info
            "No completed experiments were found."
            {})))
      (println "\n===== Best runs =====")

      (doseq [architecture architectures
              :let [best (best-run runs architecture)]
              :when best]

        (println
          "Architecture:" architecture
          "| Seed:" (:seed best)
          "| Validation BCE:"
          (get-in best [:result :validation-bce])))

      (let [summary (create-summary runs)

            csv-file (io/file run-dir "comparison.csv")

            csv-lines
            (for [{:keys [architecture runs metric mean std]}
                  summary]

              (str architecture ","
                   runs ","
                   metric ","
                   mean ","
                   (if (some? std) std "")))]

        (doseq [architecture architectures]

          (let [rows
                (filter
                  #(= architecture (:architecture %))
                  summary)

                completed
                (count
                  (filter
                    #(= architecture (:architecture %))
                    runs))]

            (println
              "\n===="
              architecture
              "(" completed "/ 5 runs) ====")

            (doseq [{:keys [metric mean std]} rows]

              (printf
                "%-23s mean: %.4f | std: %s%n"
                metric
                mean
                (if (some? std)
                  (format "%.4f" std)
                  "N/A")))))

        (spit csv-file
              (str "architecture,runs,metric,mean,std\n"
                   (str/join "\n" csv-lines)
                   "\n"))

        (println
          "\nComparison saved to:"
          (.getPath csv-file))))))
