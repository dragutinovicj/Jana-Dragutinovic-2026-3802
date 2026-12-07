(ns neurovoice.batch-test
  (:require [midje.sweet :refer :all]
            [neurovoice.batch :as batch]))


(fact "CSV values are escaped correctly"
      (batch/csv-value "hello,world")
      => "\"hello,world\""

      (batch/csv-value "a\"b")
      => "\"a\"\"b\""

      (batch/csv-value nil)
      => "\"\"")


(fact "Subject splits do not overlap"
      (let [files
            (vec
              (for [label [0 1]
                    index (range 20)]
                {:subject-id (str label "-subject-" index)
                 :label label}))

            splits (batch/assign-splits files)]

        (count splits) => 40

        (every?
          #{"train" "validation" "test"}
          (vals splits))
        => true))


(fact "Recordings from the same subject share a split"
      (let [files
            [{:subject-id "person-1" :label 0}
             {:subject-id "person-1" :label 0}
             {:subject-id "person-2" :label 1}
             {:subject-id "person-3" :label 1}]

            splits (batch/assign-splits files)]

        (count splits) => 3

        (contains? splits "person-1") => true))