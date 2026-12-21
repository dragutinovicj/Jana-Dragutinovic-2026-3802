(ns neurovoice.checkpoint
  (:require [clojure.java.io :as io]
            [uncomplicate.neanderthal.core :as n])
  (:import [java.nio.channels FileChannel]
           [java.nio.file OpenOption StandardOpenOption]))


(defn save-network! [network path]
  (let [file (io/file path)]

    (io/make-parents file)

    (with-open [channel
                (FileChannel/open
                  (.toPath file)
                  (into-array
                    OpenOption
                    [StandardOpenOption/CREATE
                     StandardOpenOption/READ
                     StandardOpenOption/WRITE
                     StandardOpenOption/TRUNCATE_EXISTING]))]

      (n/transfer! network channel)

      (.force channel true))

    (println "Network saved to:" path)

    path))


(defn load-network! [network path]
  (let [file (io/file path)]

    (when-not (.isFile file)
      (throw
        (ex-info "Model file does not exist."
                 {:path path})))

    (with-open [channel
                (FileChannel/open
                  (.toPath file)
                  (into-array
                    OpenOption
                    [StandardOpenOption/READ]))]

      (n/transfer! channel network))

    (println "Network loaded from:" path)

    network))