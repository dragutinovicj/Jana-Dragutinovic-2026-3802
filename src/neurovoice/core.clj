(ns neurovoice.core
  (:require [clojure.java.io :as io]
            [neurovoice.neanderthal-f0 :as nf0])
  (:import [javax.sound.sampled AudioSystem
                                AudioFormat
                                AudioFormat$Encoding]
           [java.nio ByteBuffer ByteOrder])
  (:gen-class))

(defn read-sample [data position]
  (let [low (bit-and 255 (aget data position))
        high (aget data (inc position))]
    (/ (+ low (bit-shift-left high 8))
       32768.0)))

(defn read-audio-original [file-path]
  (with-open [input (AudioSystem/getAudioInputStream
                      (io/file file-path))]

    (let [format (.getFormat input)
          channels (.getChannels format)
          sample-rate (.getSampleRate format)

          pcm-format (AudioFormat.
                       AudioFormat$Encoding/PCM_SIGNED
                       sample-rate
                       16
                       channels
                       (* 2 channels)
                       sample-rate
                       false)]

      (with-open [audio (AudioSystem/getAudioInputStream
                          pcm-format input)]

        (let [^bytes data (.readAllBytes audio)

              frame-size (* 2 channels)

              sample-count (quot (alength data) frame-size)

              ^doubles samples (double-array sample-count)]

          (dotimes [i sample-count]

            (let [position (* i frame-size)

                  total
                  (loop [channel 0
                         sum 0.0]

                    (if (< channel channels)

                      (recur
                        (inc channel)
                        (+ sum
                           (read-sample
                             data
                             (+ position (* 2 channel)))))
                      sum))]

              (aset-double samples i
                           (/ total channels))))

          {:samples (vec samples)
           :sample-rate sample-rate})))))


(defn read-audio [file-path]
  (with-open [input
              (AudioSystem/getAudioInputStream
                (io/file file-path))]

    (let [format (.getFormat input)
          channels (.getChannels format)
          sample-rate (.getSampleRate format)

          pcm-format
          (AudioFormat.
            AudioFormat$Encoding/PCM_SIGNED
            sample-rate
            16
            channels
            (* 2 channels)
            sample-rate
            false)]

      (with-open [audio
                  (AudioSystem/getAudioInputStream
                    pcm-format input)]

        (let [^bytes data (.readAllBytes audio)

              frame-size (* 2 channels)
              sample-count (quot (alength data) frame-size)

              ^ByteBuffer buffer
              (doto (ByteBuffer/wrap data)
                (.order ByteOrder/LITTLE_ENDIAN))

              ^doubles samples (double-array sample-count)]

          (if (= channels 1)

            (dotimes [i sample-count]
              (aset-double
                samples
                i
                (/ (double
                     (.getShort buffer (int (* i 2))))
                   32768.0)))

            (dotimes [i sample-count]
              (let [position (* i frame-size)

                    total
                    (loop [channel 0
                           sum 0.0]
                      (if (< channel channels)
                        (recur
                          (inc channel)
                          (+ sum
                             (/ (double
                                  (.getShort
                                    buffer
                                    (int (+ position
                                            (* 2 channel)))))
                                32768.0)))
                        sum))]

                (aset-double samples i
                             (/ total channels)))))

          {:samples (vec samples)
           :sample-rate sample-rate})))))



(defn average [signal]
  (/ (reduce + signal) (count signal)))

(defn standard-deviation [values]
  (when (seq values)
    (let [mean-value (average values)
          squared-differences
          (map (fn [value]
                 (* (- value mean-value)
                    (- value mean-value)))
               values)]

      (Math/sqrt (average squared-differences)))))

;; Maksimalna amplituda
(defn amplitude [signal]
  (apply max (map abs signal)))


;; RMS vrednost signala
(defn rms [signal]
  (Math/sqrt
    (/ (reduce + (map #(* % %) signal))
       (count signal))))


;; Energija signala
(defn energy [signal]
  (reduce + (map #(* % %) signal)))


;; Raspon signala
(defn peak-to-peak [signal]
  (- (apply max signal)
     (apply min signal)))

(defn normalize-signal [signal]
  (let [peak (if (seq signal)
               (amplitude signal)
               0)]
    (if (zero? peak)
      (vec signal)
      (mapv #(/ % peak) signal))))

(defn autocorrelation [signal lag]
  (when (or (not (integer? lag)) (neg? lag))
    (throw (IllegalArgumentException.
             "Lag must be a non-negative integer")))

  (reduce + 0
          (map * signal (drop lag signal))))

(defn normalized-autocorrelation [signal lag]
  (when (or (not (integer? lag)) (neg? lag))
    (throw (IllegalArgumentException.
             "Lag must be a non-negative integer")))

  (let [samples (if (vector? signal)
                  signal
                  (vec signal))

        n (count samples)

        limit (- n lag)]

    (if (<= limit 0)
      0.0

      (loop [i 0
             correlation 0.0
             energy-first 0.0
             energy-second 0.0]

        (if (= i limit)

          (let [denominator
                (Math/sqrt
                  (* energy-first energy-second))]

            (if (zero? denominator)
              0.0
              (/ correlation denominator)))

          (let [x (double (nth samples i))
                y (double (nth samples (+ i lag)))]

            (recur
              (inc i)

              (+ correlation (* x y))

              (+ energy-first (* x x))

              (+ energy-second (* y y)))))))))

(defn fundamental-frequency-clojure [signal sample-rate]
  (when (not (pos? sample-rate))
    (throw (IllegalArgumentException.
             "Sample rate must be positive")))

  (when (seq signal)
    (let [mean-value (average signal)
          centered (mapv #(- % mean-value) signal)

          min-lag (max 1 (int (Math/ceil (/ sample-rate 400.0))))
          max-lag (min (dec (count signal))
                       (int (Math/floor (/ sample-rate 80.0))))]

      (when (and (<= min-lag max-lag)
                 (> (rms centered) 0.01))

        (let [lags (range min-lag (inc max-lag))
              correlation (memoize
                            (fn [lag]
                              (normalized-autocorrelation centered lag)))

              peaks (filter
                      (fn [lag]
                              (and (> (correlation lag) 0.9)
                                   (> (correlation lag) (correlation (dec lag)))
                                   (>= (correlation lag) (correlation (inc lag)))))
                              lags)
              best-lag (first peaks)]

         (when best-lag
           (/ (double sample-rate) best-lag)))))))


(defn fundamental-frequency-neanderthal [signal sample-rate]
  (when-not (pos? sample-rate)
    (throw (IllegalArgumentException.
             "Sample rate must be positive")))

  (when (seq signal)
    (let [mean-value (average signal)
          centered (mapv #(- % mean-value) signal)

          min-lag (max 1
                       (int (Math/ceil (/ sample-rate 400.0))))
          max-lag (min (dec (count signal))
                       (int (Math/floor (/ sample-rate 80.0))))]

      (when (and (<= min-lag max-lag)
                 (> (rms centered) 0.01))

        (let [first-lag (dec min-lag)
              last-lag (min (dec (count centered))
                            (inc max-lag))

              correlations
              (nf0/lag-correlations-direct
                centered first-lag last-lag)

              correlation
              (fn [lag]
                (if (<= first-lag lag last-lag)
                  (nth correlations (- lag first-lag))
                  0.0))

              best-lag
              (first
                (filter
                  (fn [lag]
                    (and (> (correlation lag) 0.9)
                         (> (correlation lag)
                            (correlation (dec lag)))
                         (>= (correlation lag)
                             (correlation (inc lag)))))
                  (range min-lag (inc max-lag))))]

          (when best-lag
            (/ (double sample-rate) best-lag)))))))


(defn fundamental-frequency [signal sample-rate]
  (fundamental-frequency-neanderthal signal sample-rate))



(defn analyze-f0 [signal sample-rate]
  (let [frequency (fundamental-frequency signal sample-rate)]
    (when frequency
      (let [mean-value (average signal)
            centered (mapv #(- % mean-value) signal)
            lag (int (Math/round (/ sample-rate frequency)))
            correlation (normalized-autocorrelation centered lag)]
        {:frequency frequency
         :correlation correlation}))))

;; Analiza svih karakteristika
(defn analyze-signal [signal]
  {:average (average signal)
   :amplitude (amplitude signal)
   :rms (rms signal)
   :energy (energy signal)
   :peak-to-peak (peak-to-peak signal)})

(defn split-signal [signal segment-size]
  (when (<= segment-size 0)
    (throw (IllegalArgumentException.
             "Segment size must be positive")))
  (mapv vec (partition-all segment-size signal)))

(defn analyze-segments [signal segment-size]
  (mapv analyze-signal
        (split-signal signal segment-size)))

(defn f0-estimates [signal sample-rate segment-size]
  (->> (split-signal signal segment-size)
       (filter #(> (rms %) 0.01))
       (map #(fundamental-frequency % sample-rate))
       (remove nil?)
       vec))

(defn analyze-f0-segments [signal sample-rate segment-size]
  (->> (split-signal signal segment-size)
       (map-indexed
         (fn [index segment]
           (when-let [result (analyze-f0 segment sample-rate)]
             (assoc result
               :segment-index index
               :time-seconds (/ (* index segment-size)
                                (double sample-rate))))))
       (remove nil?)
       vec))

(defn f0-variability [f0-analysis]
  (let [frequencies (map :frequency f0-analysis)]
    (when (seq frequencies)
      {:mean-f0 (average frequencies)
       :std-f0 (standard-deviation frequencies)})))

(defn f0-changes [f0-analysis]
  (->> (partition 2 1 f0-analysis)
       (filter (fn [[first-segment second-segment]]
                 (= (:segment-index second-segment)
                    (inc (:segment-index first-segment)))))
       (map (fn [[first-segment second-segment]]
              (Math/abs
                 (double
                   (- (:frequency second-segment)
                      (:frequency first-segment))))))
       vec))

(defn f0-coverage [total-segments f0-analysis]
  (if (pos? total-segments)
    (* 100.0
       (/ (count f0-analysis) total-segments))
    0.0))

(defn cycle-peaks
  ([signal sample-rate]
   (cycle-peaks
     signal
     sample-rate
     (fundamental-frequency signal sample-rate)))

  ([signal sample-rate frequency]
    (if frequency
      (let [expected-period (/ sample-rate frequency)
            min-distance (* 0.7 expected-period)
            threshold (* 0.2 (amplitude signal))

            peaks (->> (range 1 (dec (count signal)))
                       (filter
                         (fn [i]
                           (and (> (nth signal i) threshold)
                                (> (nth signal i)
                                   (nth signal (dec i)))
                                (>= (nth signal i)
                                    (nth signal (inc i)))))))]
        (reduce
          (fn [result peak]
            (if (or (empty? result)
                    (>= (- peak (last result)) min-distance))
              (conj result peak)
              result))
          []
          peaks))
      [])))

(defn cycle-periods [peaks sample-rate]
  (when-not (pos? sample-rate)
    (throw (IllegalArgumentException.
             "Sample rate must be positive")))
  (->> (partition 2 1 peaks)
       (map (fn [[first-peak second-peak]]
              (/ (- second-peak first-peak)
                 (double sample-rate))))
       vec))

(defn valid-cycle-periods [periods frequency]
  (if (and frequency (pos? frequency))
    (let [expected-period (/ 1.0 frequency)
          min-period (* 0.8 expected-period)
          max-period (* 1.2 expected-period)]

      (->> periods
           (filter #(<= min-period % max-period))
           vec))
    []))

(defn longest-valid-cycle-run [periods frequency]
  (when (and frequency (pos? frequency))
    (let [expected-period (/ 1.0 frequency)
          min-period (* 0.8 expected-period)
          max-period (* 1.2 expected-period)

          indexed-periods
          (map-indexed
            (fn [index period]
              {:index  index
               :period period
               :valid (and (number? period)
                           (<= min-period period max-period))})
            periods)

          runs
          (->> indexed-periods
               (partition-by :valid)
               (filter (fn [run]
                         (:valid (first run))))
               (map (fn [run]
                      {:start-index (:index (first run))
                       :periods (mapv :period run)}))
               (filter (fn [run]
                         (>= (count (:periods run)) 5))))]

      (first
        (sort-by (fn [run]
                   (- (count (:periods run))))
                 runs)))))

(defn jitter-local [periods]
  (when (and (>= (count periods) 3)
             (every? pos? periods))
    (let [differences
          (map (fn [[first-period second-period]]
                 (Math/abs
                   (- second-period first-period)))
               (partition 2 1 periods))

          mean-difference (average differences)
          mean-period (average periods)]

      (* 100.0 (/ mean-difference mean-period)))))

(defn shimmer-local [amplitudes]
  (when (and (>= (count amplitudes) 3)
             (every? pos? amplitudes))
    (let [differences
          (map (fn [[first-amplitude second-amplitude]]
                 (Math/abs
                   (- second-amplitude first-amplitude)))
           (partition 2 1 amplitudes))

          mean-difference (average differences)
          mean-amplitude (average amplitudes)]

      (* 100.0 (/ mean-difference mean-amplitude)))))

(defn cycle-amplitudes [signal peaks]
  (->> (partition 2 1 peaks)
       (map (fn [[start end]]
              (peak-to-peak (subvec (vec signal) start end))))
       vec))

(defn cycle-shimmer [signal peaks sample-rate frequency]
  (when (and frequency (pos? frequency))
    (let [periods (cycle-periods peaks sample-rate)
          valid-periods (valid-cycle-periods periods frequency)]

      (when (and (>= (count periods) 3)
                 (= (count periods) (count valid-periods)))

        (shimmer-local
          (cycle-amplitudes signal peaks))))))

(defn cycle-jitter [peaks sample-rate frequency]
  (when (and frequency (pos? frequency))
    (let [periods (cycle-periods peaks sample-rate)
          valid-periods (valid-cycle-periods periods frequency)]

      (when (and (>= (count periods) 3)
                 (= (count periods) (count valid-periods)))

        (jitter-local periods)))))

(defn cycle-features [signal peaks sample-rate frequency]
  (when (and frequency
             (pos? frequency)
             (pos? sample-rate))
    (let [periods (cycle-periods peaks sample-rate)
          run (longest-valid-cycle-run periods frequency)]

      (when run
        (let [start (:start-index run)
              run-periods (:periods run)
              end (+ start (count run-periods) 1)

              run-peaks (subvec (vec peaks) start end)

              amplitudes (cycle-amplitudes signal run-peaks)]

          {:jitter (jitter-local run-periods)
           :shimmer (shimmer-local amplitudes)
           :cycle-count (count run-periods)})))))


(defn analyze-cycle-segments
  ([samples sample-rate segment-size]
   (analyze-cycle-segments
     samples
     sample-rate
     segment-size
     (analyze-f0-segments samples sample-rate segment-size)))

  ([samples sample-rate segment-size f0-analysis]

  (let [segments (split-signal samples segment-size)]

    (->> f0-analysis

         (keep
           (fn [{:keys [segment-index frequency]}]

               (let [segment (nth segments segment-index)

                     peaks (cycle-peaks segment sample-rate frequency)

                     features (cycle-features
                                segment peaks sample-rate frequency)]

                 (when features
                   (assoc features
                     :segment-index segment-index
                     :frequency frequency)))))
         vec))))

(defn average-cycle-features [cycle-analysis]
  (when (seq cycle-analysis)
    {:mean-jitter
     (average (map :jitter cycle-analysis))

     :mean-shimmer
     (average (map :shimmer cycle-analysis))

     :analyzed-segments
     (count cycle-analysis)

     :total-cycles
     (reduce + (map :cycle-count cycle-analysis))}))

(defn cycle-analysis-coverage [total-segments cycle-analysis]
  (if (pos? total-segments)
    (* 100.0
       (/ (count cycle-analysis)
          total-segments))
    0.0))

(defn hnr-from-correlation [correlation]
  (when (and (number? correlation)
             (> correlation 0.0)
             (< correlation 1.0))

    (* 10.0
       (/ (Math/log (/ correlation
                       (- 1.0 correlation)))
          (Math/log 10.0)))))

(defn average-hnr [f0-analysis]
  (let [hnr-values
        (->> f0-analysis
             (map :correlation)
             (map hnr-from-correlation)
             (remove nil?))]

    (when (seq hnr-values)
      (average hnr-values))))

;; Pokretanje programa
(defn -main [& args]

  (doseq [path (if (seq args)
                 args
                 ["resources/audio/healthy.wav"
                  "resources/audio/parkinsons.wav"])]

    (if (.exists (io/file path))

      (let [{:keys [samples sample-rate]} (read-audio path)
            result (analyze-signal samples)

            segment-size (max 1 (int (* sample-rate 0.1)))
            segments (analyze-segments samples segment-size)
            normalized-samples (normalize-signal samples)

            f0-analysis (analyze-f0-segments samples sample-rate segment-size)

            f0-values (mapv :frequency f0-analysis)

            f0-variation (f0-variability f0-analysis)

            f0-differences (f0-changes f0-analysis)

            cycle-analysis (analyze-cycle-segments
                             samples sample-rate segment-size f0-analysis)

            cycle-summary (average-cycle-features cycle-analysis)]
        

        (println "\nFile:" path)
        (println "Sample rate:" sample-rate "Hz")
        (println "Duration:" (/ (count samples) sample-rate) "seconds")
        (println "Average:" (:average result))
        (println "Amplitude:" (:amplitude result))
        (println "RMS:" (:rms result))
        (println "Energy:" (:energy result))
        (println "Peak-to-peak:" (:peak-to-peak result))

        (println "Number of segments:" (count segments))
        (println "First five RMS values:"
                 (mapv :rms (take 5 segments)))

        (println "Number of F0 estimates:" (count f0-values))

        (println "First ten F0 estimates (Hz):"
                 (vec (take 10 f0-values)))

        (when (seq f0-values)
          (println "Average F0 (Hz):" (average f0-values)))

        (when f0-variation
          (println "F0 standard deviation (Hz):"
                   (:std-f0 f0-variation)))

        (println "Number of F0 analyses:" (count f0-analysis))

        (println "F0 coverage (%):"
                 (f0-coverage (count segments) f0-analysis))

        (println "First five F0 analyses:"
                 (vec (take 5 f0-analysis)))

        (when (seq f0-analysis)
          (println "Average correlation:"
                   (average (map :correlation f0-analysis))))

        (when-let [hnr (average-hnr f0-analysis)]
          (println "Estimated average HNR (dB):" hnr))

        (when (seq f0-differences)
          (println "Mean absolute F0 chabge (Hz):"
                   (average f0-differences)))

        (println "Normalized amplitude:"
               (amplitude normalized-samples))

        (println "Normalized RMS:"
               (rms normalized-samples))

        (when (seq f0-analysis)
          (let [first-result (first f0-analysis)
                first-index (:segment-index first-result)

                segment (nth (split-signal samples segment-size)
                             first-index)

                frequency (:frequency first-result)

                peaks (cycle-peaks segment sample-rate frequency)
                periods (cycle-periods peaks sample-rate)

                valid-periods (valid-cycle-periods periods frequency)

                jitter (cycle-jitter peaks sample-rate frequency)

                shimmer (cycle-shimmer segment peaks sample-rate frequency)

                features (cycle-features segment peaks sample-rate frequency)]

            (println "Number of detected cycle peaks:"
                     (count peaks))

            (println "First five cycle peaks:"
                     (vec (take 5 peaks)))

            (println "First five cycle periods (seconds):"
                     (vec (take 5 periods)))

            (println "Expected cycle period (seconds):"
                     (/ 1.0 frequency))

            (println "Number of cycle intervals:"
                     (count periods))

            (println "Number of valid cycle intervals:"
                     (count valid-periods))

            (println "Jitter local (%):"
                     (if (some? jitter)
                       jitter
                       "Not available"))

            (println "Shimmer local (%):"
                     (if (some? shimmer)
                       shimmer
                       "Not available"))

            (println "Jitter from valid cycle run (%):"
                     (if-let [value (:jitter features)]
                       value
                       "Not available"))

            (println "Shimmer from valid cycle run (%):"
                     (if-let [value (:shimmer features)]
                       value
                       "Not available"))

            (println "Count used:"
                     (or (:cycle-count features) 0))

            (println "Number of analyzed cycle segments:"
                     (count cycle-analysis))

            (when cycle-summary
              (println "Average jitter (%):"
                       (:mean-jitter cycle-summary))
              (println "Average shimmer (%):"
                       (:mean-shimmer cycle-summary))
              (println "Total analyzed cycles:"
                       (:total-cycles cycle-summary))))))


      (println "File not found:" path))))