(ns neurovoice.batch
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [neurovoice.core :as nv]))

(defn wav-files [root]
  (->> (file-seq (io/file root))
       (filter #(.isFile %))
       (filter #(str/ends-with?
                  (str/lower-case (.getName %))
                  ".wav"))
       (sort-by #(.getPath %))
       vec))

(defn relative-parts [root file]
  (let [relative (.relativize
                   (.toPath (.getCanonicalFile (io/file root)))
                   (.toPath (.getCanonicalFile file)))]
    (mapv str (iterator-seq (.iterator relative)))))

(defn file-info [root file]
  (let [parts (relative-parts root file)
        group (first parts)
        subject-folders (butlast (rest parts))

        label (case group
                "28 People with Parkinson's disease" 1
                "22 Elderly Healthy Control" 0
                nil)]

    (when (and label (seq subject-folders))
      {:file           (.getPath file)
       :subject-id     (str/join "/" (cons group subject-folders))
       :recording-type (or (re-find #"^[A-Za-z]+"
                                    (.getName file))
                           "unknown")
       :label label})))

(defn dataset-files [root]
  (->> (wav-files root)
       (keep #(file-info root %))
       vec))

(defn finite-value [value]
  (when (and (number? value)
             (Double/isFinite (double value)))
    value))

(defn extract-features [path]
  (let [{:keys [samples sample-rate]} (nv/read-audio path)

        segment-size (max 1 (int (* sample-rate 0.1)))
        segments (nv/split-signal samples segment-size)

        signal-analysis (nv/analyze-signal samples)

        f0-analysis (nv/analyze-f0-segments samples sample-rate segment-size)

        f0-summary (nv/f0-variability f0-analysis)

        cycle-analysis (nv/analyze-cycle-segments samples sample-rate segment-size f0-analysis)

        cycle-summary (nv/average-cycle-features cycle-analysis)]
    {:sample-rate sample-rate
     :duration (/ (count samples) sample-rate)

     :rms (:rms signal-analysis)
     :amplitude (:amplitude signal-analysis)

     :mean-f0 (:mean-f0 f0-summary)
     :std-f0 (:std-f0 f0-summary)

     :f0-coverage (nv/f0-coverage (count segments) f0-analysis)

     :hnr (nv/average-hnr f0-analysis)

     :jitter (:mean-jitter cycle-summary)
     :shimmer (:mean-shimmer cycle-summary)

     :cycle-coverage (nv/cycle-analysis-coverage (count segments) cycle-analysis)

     :analyzed-segments (count cycle-analysis)

     :total-cycles (or (:total-cycles cycle-summary) 0)}
    ))


(def columns
  [:file :subject-id :recording-type :label :split
   :status :error
   :sample-rate :duration :rms :amplitude
   :mean-f0 :std-f0 :f0-coverage :hnr
   :jitter :shimmer :cycle-coverage
   :analyzed-segments :total-cycles])

(defn csv-value [value]
  (let [content (if (nil? value) "" (str value))]
    (str "\""
         (str/replace content "\"" "\"\"")
         "\"")))

(defn csv-line [values]
  (str (str/join "," (map csv-value values)) "\n"))

(defn write-csv [path rows]
  (io/make-parents path)

  (with-open [writer (io/writer path)]
    (.write writer
            (csv-line (map name columns)))

    (doseq [row rows]
      (.write writer
              (csv-line (map #(get row %) columns))))))

(defn assign-splits [files]
  (let [subjects
        (->> files
             (map #(select-keys % [:subject-id :label]))
             distinct
             vec)

        conflicting-subjects
        (->> subjects
             (group-by :subject-id)
             (filter (fn [[_ records]]
                       (> (count records) 1))))]

    (when (seq conflicting-subjects)
      (throw
        (IllegalArgumentException.
          "A subject has conflicting labels")))

    (->> subjects
         (group-by :label)
         (mapcat
           (fn [[_ group]]
             (let [ordered
                   (vec
                     (sort-by
                       #(hash (str "neurovoice-2026-"
                                   (:subject-id %)))
                       group))

                   n (count ordered)
                   train-end (int (* n 0.7))
                   validation-end (int (* n 0.85))]

               (map-indexed
                 (fn [index subject]
                   [(:subject-id subject)
                    (cond
                      (< index train-end) "train"
                      (< index validation-end) "validation"
                      :else "test")])
                 ordered))))
         (into {}))))

(defn process-file [info split]
  (try
    (merge info
           {:split split
            :status "ok"
            :error nil}
           (extract-features (:file info)))

    (catch Exception exception
      (merge info
             {:split split
              :status "error"
              :error (or (.getMessage exception)
                         "Unknown processing error")}))))

(defn -main [& args]
  (let [root (or (first args) "resources/dataset")
        output-dir "resources/output"
        files (dataset-files root)]

    (when (empty? files)
      (throw
        (IllegalArgumentException.
          (str "No labeled WAV files found in: " root))))

  (let [splits (assign-splits files)

        results
        (mapv
          (fn [info]
            (println "Processing:" (:file info))

            (process-file info
                          (get splits (:subject-id info))))

          files)

        successful
        (filterv #(= "ok" (:status %)) results)]

    (write-csv
      (str output-dir "/all_features.csv")
      results)

    (doseq [split ["train" "validation" "test"]]
      (write-csv
        (str output-dir "/" split ".csv")

        (filter #(= split (:split %))
                successful)))

    (println "\nTotal WAV files:" (count results))

    (println "Successfully processed:" (count successful))

    (println "Processing errors:" (- (count results) (count successful)))

    (doseq [split ["train" "validation" "test"]]
      (let [rows (filter #(= split (:split %))
                         successful)]

        (println split
                 "recordings:" (count rows)
                 "subjects:" (count (distinct
                                      (map :subject-id rows))))))

    (println "\nCSV files saved in:" output-dir))))

