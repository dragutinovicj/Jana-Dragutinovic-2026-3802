
(ns neurovoice.preprocessing-test
  (:require [midje.sweet :refer :all]
            [neurovoice.preprocessing :as prep]))

(defn example-row [value label subject]
  (assoc
    (zipmap prep/feature-columns
            (repeat (str value)))
    :label (str label)
    :subject-id subject))

(fact "Median of an odd number of values"
      (prep/median [5 1 3])
      => 3)

(fact "Median of an even number of values"
      (prep/median [1 2 3 4])
      => 2.5)

(fact "Missing numeric value"
      (prep/parse-number "")
      => nil)

(fact "Non-finite numeric value"
      (prep/parse-number "NaN")
      => nil)

(fact "Training data is standardized"
      (let [train [(example-row 1 0 "person-1")
                   (example-row 3 1 "person-2")]

            preprocessor (prep/fit-preprocessor train)
            transformed (prep/transform-dataset
                          preprocessor train)]

        (first (:inputs (first transformed)))
        => (roughly -1.0 0.000001)

        (first (:inputs (second transformed)))
        => (roughly 1.0 0.000001)))

(fact "Missing values use the training median"
      (let [train [(example-row 1 0 "person-1")
                   (example-row 3 1 "person-2")]

            preprocessor (prep/fit-preprocessor train)

            test-row (assoc
                       (example-row 100 1 "person-3")
                       :rms "")

            transformed (prep/transform-row
                          preprocessor test-row)]

        (first (:inputs transformed))
        => (roughly 0.0 0.000001)))

(fact "Test data does not change training statistics"
      (let [train [(example-row 1 0 "person-1")
                   (example-row 3 1 "person-2")]

            preprocessor (prep/fit-preprocessor train)

            test-row (example-row 999 1 "person-3")]

        (prep/transform-row preprocessor test-row)

        (get-in preprocessor [:statistics :rms :mean])
        => 2.0))
