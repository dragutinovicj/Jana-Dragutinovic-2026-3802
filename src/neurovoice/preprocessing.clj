(ns neurovoice.preprocessing
  (:require [clojure.data.csv :as csv]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]))

(def feature-columns
  [:rms :mean-f0 :std-f0 :hnr :jitter :shimmer :f0-coverage :cycle-coverage
   ])

(defn read-csv [path]
  (with-open [reader (io/reader path)]
    (let [rows (doall (csv/read-csv reader))
          header (mapv
                   (comp keyword
                         #(str/replace-first % #"^\uFEFF" ""))
                   (first rows))]
      (mapv #(zipmap header %) (rest rows)))))

(defn parse-number [value]
  (when (and (some? value)
             (not (str/blank? (str value))))
    (try
      (let [number (Double/parseDouble (str value))]
        (when (Double/isFinite number)
          number))
      (catch NumberFormatException _
        nil))))


(defn feature-value [row feature]
  (parse-number (get row feature)))

(defn median [values]
  (let [ordered (vec (sort values))
        n (count ordered)]
    (when (pos? n)
      (if (odd? n)
        (nth ordered (quot n 2))
        (/ (+ (nth ordered (dec (quot n 2)))
              (nth ordered (quot n 2)))
           2.0)))))

(defn mean [values]
  (when (seq values)
    (/ (reduce + 0.0 values)
       (count values))))

(defn standard-deviation [values]
  (let [avg (mean values)]
    (when avg
      (Math/sqrt
        (/ (reduce +
                   0.0
                   (map #(Math/pow (- % avg) 2) values))
           (count values))))))


(defn fit-preprocessor [training-rows]
  (when (empty? training-rows)
    (throw
      (IllegalArgumentException.
        "Training dataset is emptz")))

  (let [median
        (into {}
              (for [feature feature-columns]
                (let [values
                      (keep #(feature-value % feature)
                            training-rows)]

                  (when (empty? values)
                    (throw
                      (IllegalArgumentException.
                        (str "No training values for: "
                             (name feature)))))

                  [feature (median values)])))

        statistocs
        (into {}
              (for [feature feature-columns]
                (let [values
                      (mapv
                        #(or (feature-value % feature)
                             (get median feature))
                        training-rows)

                      avg (mean values)
                      std (standard-deviation values)]

                  [feature
                   {:median (get median feature)
                    :mean avg
                    :std (if (pos? std) std 1.0)}])))]

    {:features feature-columns
     :statistics statistocs}))

(defn transform-row [preprocessor row]
  (let [inputs
        (mapv
          (fn [feature]
            (let [{:keys [median mean std]}
                  (get-in preprocessor
                          [:statistics feature])

                  value
                  (or (feature-value row feature)
                      median)]

              (/ (- value mean) std)))
          (:features preprocessor))

        target (parse-number (:label row))]

    (when-not (contains? #{0.0 1.0} target)
      (throw
        (IllegalArgumentException.
          (str "Invalis label: " (:label row)))))

    {:inputs inputs
     :target target
     :subject-id (:subject-id row)
     :recording-type (:recording-type row)
     :file (:file row)}))

(defn transform-dataset [preprocessor rows]
  (mapv #(transform-row preprocessor %) rows))

(defn -main [& args]
  (let [input-dir (or (first args)
                      "resources/output/vowels16k")
        output-dir (or (second args)
                       "resources/output/preprocessed16k")

        train (read-csv
                (str input-dir "/train.csv"))

        validation (read-csv
                     (str input-dir "/validation.csv"))

        test (read-csv
               (str input-dir "/test.csv"))

        preprocessor (fit-preprocessor train)

        train-data
        (transform-dataset preprocessor train)

        validation-data
        (transform-dataset preprocessor validation)

        test-data
        (transform-dataset preprocessor test)]

    (.mkdirs (io/file output-dir))

    (spit
      (str output-dir "/preprocessor.edn")
      (pr-str preprocessor))

    (spit
      (str output-dir "/train.edn")
      (pr-str train-data))

    (spit
      (str output-dir "/validation.edn")
      (pr-str validation-data))

    (spit
      (str output-dir "/test.edn")
      (pr-str test-data))

    (println "Preprocessing completed successfully")

    (println "Input features:"
             (:features preprocessor))

    (println "Train recordings:"
             (count train-data))

    (println "Validation recordings:"
             (count validation-data))

    (println "Test recordings:"
             (count test-data))

    (println "Input vector size:"
             (count (:inputs (first train-data))))

    (println "Files saved in:" output-dir)))

