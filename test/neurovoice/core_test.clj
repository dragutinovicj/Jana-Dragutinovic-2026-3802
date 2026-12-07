(ns neurovoice.core-test
  (:require [midje.sweet :refer :all]
            [neurovoice.core :as nv])
  (:import [java.io ByteArrayInputStream]
           [javax.sound.sampled AudioFormat
                                AudioInputStream
                                AudioSystem
                                AudioFileFormat$Type]))


(fact "Average signal value"
      (nv/average [2 4 6]) => 4)


(fact "Maximum signal amplitude"
      (nv/amplitude [-2 1 3]) => 3)


(fact "RMS signal value"
      (nv/rms [3 3]) => (roughly 3.0 0.0001))


(fact "Signal energy"
      (nv/energy [1 2 3]) => 14)


(fact "Peak-to-peak amplitude"
      (nv/peak-to-peak [-2 0 5]) => 7)


(fact "Complete signal analysis"
      (:energy (nv/analyze-signal [1 2 3])) => 14)

(fact "Normalizing signal amplitude"
      (nv/normalize-signal [2.0 -4.0 1.0])
      => [0.5 -1.0 0.25])


(fact "Normalizing a silent signal"
      (nv/normalize-signal [0.0 0.0 0.0])
      => [0.0 0.0 0.0])


(fact "Normalizing an empty signal"
      (nv/normalize-signal [])
      => [])


(fact "Reading 16-bit audio samples"
      (nv/read-sample (byte-array [0 64]) 0) => 0.5
      (nv/read-sample (byte-array [0 -64]) 0) => -0.5)


(fact "Reading a WAV audio file"
      (let [data (byte-array [0 0 0 64 0 -64])
            format (AudioFormat. (float 8000) 16 1 true false)
            file (java.io.File/createTempFile
                   "neurovoice-test-" ".wav")]

        (try
          (with-open [input (AudioInputStream.
                              (ByteArrayInputStream. data)
                              format
                              3)]
            (AudioSystem/write
              input AudioFileFormat$Type/WAVE file))

          (let [audio (nv/read-audio (.getAbsolutePath file))]
            (:sample-rate audio) => (roughly 8000.0 0.01)
            (:samples audio) => [0.0 0.5 -0.5])

          (finally
            (.delete file)))))

(fact "Splitting signal into segments"
      (nv/split-signal [1 2 3 4 5] 2)
      => [[1 2] [3 4] [5]])

(fact "Analyzing signal segments"
      (mapv :average
            (nv/analyze-segments [2 4 6 8] 2))
      => [3 7])

(fact "Autocorrelation with zero lag"
      (nv/autocorrelation [1 2 3] 0) => 14)


(fact "Autocorrelation with one sample lag"
      (nv/autocorrelation [1 2 3] 1) => 8)


(fact "Autocorrelation with two samples lag"
      (nv/autocorrelation [1 2 3] 2) => 3)


(fact "Autocorrelation of a periodic signal"
      (nv/autocorrelation [1 0 -1 0 1 0 -1 0] 4) => 2)


(fact "Autocorrelation of an empty signal"
      (nv/autocorrelation [] 0) => 0)


(fact "Autocorrelation with invalid lag"
      (nv/autocorrelation [1 2 3] -1)
      => (throws IllegalArgumentException))

(fact "Fundamental frequency of a periodic signal"
      (let [sample-rate 8000
            frequency 200
            signal (mapv
                     (fn [i]
                       (Math/sin
                         (* 2 Math/PI frequency
                            (/ i (double sample-rate)))))
                     (range 800))]

        (nv/fundamental-frequency signal sample-rate)
        => (roughly 200.0 2.0)))


(fact "Fundamental frequency of a silent signal"
      (nv/fundamental-frequency [0.0 0.0 0.0] 8000)
      => nil)


(fact "Fundamental frequency of an empty signal"
      (nv/fundamental-frequency [] 8000)
      => nil)


(fact "Fundamental frequency with invalid sample rate"
      (nv/fundamental-frequency [1 2 3] 0)
      => (throws IllegalArgumentException))

(fact "Fundamental frequency of different signals"
      (let [sample-rate 16000

            generate-signal
            (fn [frequency]
              (mapv
                (fn [i]
                  (Math/sin
                    (* 2 Math/PI frequency
                       (/ i (double sample-rate)))))
                (range 3200)))]

        (nv/fundamental-frequency
          (generate-signal 120) sample-rate)
        => (roughly 120.0 3.0)

        (nv/fundamental-frequency
          (generate-signal 300) sample-rate)
        => (roughly 300.0 5.0)))

(fact "Normalized autocorrelation of a periodic signal"
      (nv/normalized-autocorrelation
        [1 0 -1 0 1 0 -1 0] 4)
      => (roughly 1.0))


(fact "Normalized autocorrelation with zero lag"
      (nv/normalized-autocorrelation [1 2 3] 0)
      => (roughly 1.0))


(fact "Normalized autocorrelation of a silent signal"
      (nv/normalized-autocorrelation [0 0 0] 1)
      => 0.0)


(fact "Normalized autocorrelation of an empty signal"
      (nv/normalized-autocorrelation [] 0)
      => 0.0)


(fact "Normalized autocorrelation with invalid lag"
      (nv/normalized-autocorrelation [1 2 3] -1)
      => (throws IllegalArgumentException))

(fact "F0 estimates of a periodic signal"
      (let [sample-rate 8000
            frequency 200
            signal (mapv
                     (fn [i]
                       (Math/sin
                         (* 2 Math/PI frequency
                            (/ i (double sample-rate)))))
                     (range 1600))

            estimates (nv/f0-estimates signal sample-rate 800)]

        (count estimates) => 2

        (every? #(<= (Math/abs (- % 200.0)) 2.0)
                estimates)
        => true))


(fact "F0 estimates of a silent signal"
      (nv/f0-estimates [0.0 0.0 0.0 0.0] 8000 2)
      => [])

(fact "Fundamental frequency of a noisy signal"
      (let [sample-rate 8000
            frequency 200

            signal (mapv
                     (fn [i]
                       (let [time (/ i (double sample-rate))
                             sine (Math/sin
                                    (* 2 Math/PI frequency time))
                             noise (* 0.1
                                      (Math/sin
                                        (* 2 Math/PI 137 time)))]
                         (+ sine noise)))
                     (range 1600))]

        (nv/fundamental-frequency signal sample-rate)
        => (roughly 200.0 2.0)))

(fact "F0 analysis of a periodic signal"
      (let [sample-rate 8000
            frequency 200
            signal (mapv
                     (fn [i]
                       (Math/sin
                         (* 2 Math/PI frequency
                            (/ i (double sample-rate)))))
                     (range 1600))

            result (nv/analyze-f0 signal sample-rate)]

        (:frequency result) => (roughly 200.0 2.0)
        (:correlation result) => (roughly 1.0 0.01)))


(fact "F0 analysis of a silent signal"
      (nv/analyze-f0 [0.0 0.0 0.0] 8000)
      => nil)


(fact "F0 analysis of an empty signal"
      (nv/analyze-f0 [] 8000)
      => nil)

(fact "F0 analysis of signal segments"
      (let [sample-rate 8000
            frequency 200
            signal (mapv
                     (fn [i]
                       (Math/sin
                         (* 2 Math/PI frequency
                            (/ i (double sample-rate)))))
                     (range 1600))

            results (nv/analyze-f0-segments signal sample-rate 800)]

        (count results) => 2

        (every? #(<= (Math/abs (- (:frequency %) 200.0)) 2.0)
                results)
        => true

        (every? #(> (:correlation %) 0.9)
                results)
        => true))


(fact "F0 analysis of silent segments"
      (nv/analyze-f0-segments [0.0 0.0 0.0 0.0] 8000 2)
      => [])

(fact "F0 analysis preserves segment positions"
      (let [sample-rate 8000
            frequency 200

            tone (mapv
                   (fn [i]
                     (Math/sin
                       (* 2 Math/PI frequency
                          (/ i (double sample-rate)))))
                   (range 800))

            silence (vec (repeat 800 0.0))

            signal (vec (concat tone silence tone))

            results (nv/analyze-f0-segments signal sample-rate 800)]

        (count results) => 2

        (mapv :segment-index results) => [0 2]

        (mapv :time-seconds results)
        => [0.0 0.2]))

(fact "Standard deviation of signal values"
      (nv/standard-deviation [200 210 190])
      => (roughly 8.165 0.001))


(fact "Standard deviation of constant values"
      (nv/standard-deviation [200 200 200])
      => 0.0)


(fact "Standard deviation of an empty sequence"
      (nv/standard-deviation [])
      => nil)

(fact "F0 variability analysis"
      (let [analysis [{:frequency 200}
                      {:frequency 210}
                      {:frequency 190}]

            result (nv/f0-variability analysis)]

        (:mean-f0 result) => 200

        (:std-f0 result) => (roughly 8.165 0.001)))


(fact "F0 variability of an empty analysis"
      (nv/f0-variability [])
      => nil)

(fact "F0 changes between consecutive segments"
      (let [analysis [{:segment-index 0 :frequency 220}
                      {:segment-index 1 :frequency 225}
                      {:segment-index 2 :frequency 223}
                      {:segment-index 3 :frequency 230}]]

        (nv/f0-changes analysis)
        => [5.0 2.0 7.0]))


(fact "F0 changes skip non-consecutive segments"
      (let [analysis [{:segment-index 0 :frequency 220}
                      {:segment-index 1 :frequency 225}
                      {:segment-index 4 :frequency 230}
                      {:segment-index 5 :frequency 228}]]

        (nv/f0-changes analysis)
        => [5.0 2.0]))


(fact "F0 changes of an empty analysis"
      (nv/f0-changes [])
      => [])

(fact "F0 coverage of analyzed segments"
      (nv/f0-coverage 10
                      [{:frequency 200}
                       {:frequency 210}
                       {:frequency 220}])
      => (roughly 30.0 0.001))


(fact "F0 coverage of an empty signal"
      (nv/f0-coverage 0 [])
      => 0.0)


(fact "F0 coverage of all segments"
      (nv/f0-coverage 3
                      [{:frequency 200}
                       {:frequency 210}
                       {:frequency 220}])
      => (roughly 100.0 0.001))

(fact "Detecting peaks of a periodic signal"
      (let [sample-rate 8000
            frequency 200

            signal (mapv
                     (fn [i]
                       (Math/sin
                         (* 2 Math/PI frequency
                            (/ i (double sample-rate)))))
                     (range 800))

            peaks (nv/cycle-peaks signal sample-rate)]

        (count peaks) => 20

        (take 5 peaks) => [10 50 90 130 170]))

(fact "Calculating cycle periods"
      (nv/cycle-periods [10 50 90 130] 8000)
      => [0.005 0.005 0.005])

(fact "Detecting peaks in a silent signal"
      (nv/cycle-peaks [0.0 0.0 0.0 0.0] 8000)
      => [])

(fact "Cycle periods with insufficient peaks"
      (nv/cycle-periods [10] 8000)
      => [])

(fact "Cycle periods with invalid sample rate"
      (nv/cycle-periods [10 50] 0)
      => (throws IllegalArgumentException))

(fact "Filtering cycle periods by expected frequency"
      (nv/valid-cycle-periods
        [0.005 0.0045 0.003 0.0052] 200)
      => [0.005 0.0045 0.0052])


(fact "Filtering periods of a stable signal"
      (nv/valid-cycle-periods
        [0.005 0.005 0.005] 200)
      => [0.005 0.005 0.005])


(fact "Filtering periods with invalid frequency"
      (nv/valid-cycle-periods [0.005 0.006] 0)
      => [])

(fact "Cycle periods with small variations"
      (nv/cycle-periods [10 50 91 130 171] 8000)
      => [0.005 0.005125 0.004875 0.005125])

(fact "Jitter of varying cycle periods"
      (nv/jitter-local [0.0050 0.0051 0.0049])
      => (roughly 3.0 0.001))


(fact "Jitter of constant cycle periods"
      (nv/jitter-local [0.005 0.005 0.005])
      => (roughly 0.0 0.001))


(fact "Jitter with insufficient periods"
      (nv/jitter-local [0.005])
      => nil)


(fact "Jitter of an empty sequence"
      (nv/jitter-local [])
      => nil)


(fact "Jitter with invalid periods"
      (nv/jitter-local [0.005 0.0 0.005])
      => nil)

(fact "Jitter from detected cycle peaks"
      (nv/cycle-jitter [10 50 91 130 171] 8000 200)
      => (roughly 4.1408 0.001))


(fact "Jitter rejects inconsistent cycle periods"
      (nv/cycle-jitter [10 50 90 110 150] 8000 200)
      => nil)

(fact "Shimmer of varying cycle amplitudes"
      (nv/shimmer-local [0.50 0.52 0.49])
      => (roughly 4.9669 0.001))

(fact "Shimmer of constant cycle amplitudes"
      (nv/shimmer-local [0.5 0.5 0.5])
      => (roughly 0.0 0.001))

(fact "Shimmer with insufficient amplitudes"
      (nv/shimmer-local [0.5])
      => nil)

(fact "Shimmer of an empty sequence"
      (nv/shimmer-local [])
      => nil)

(fact "Shimmer with invalid amplitudes"
      (nv/shimmer-local [0.5 0.0 0.4])
      => nil)

(fact "Calculating cycle amplitudes"
      (nv/cycle-amplitudes
        [0.0 1.0 0.0 -1.0
         0.0 2.0 0.0 -2.0
         0.0 1.5 0.0 -1.5]
        [0 4 8 12])
      => [2.0 4.0 3.0])

(fact "Shimmer from cycle peaks"
      (nv/cycle-shimmer
        [0.0 1.0 0.0 -1.0
         0.0 2.0 0.0 -2.0
         0.0 1.5 0.0 -1.5
         0.0]
        [0 4 8 12]
        800
        200)
      => (roughly 50.0 0.001))

(fact "HNR from strong correlation"
      (nv/hnr-from-correlation 0.9)
      => (roughly 9.5424 0.001))

(fact "HNR from very strong correlation"
      (nv/hnr-from-correlation 0.99)
      => (roughly 19.9564 0.001))

(fact "HNR from equal periodic and noise components"
      (nv/hnr-from-correlation 0.5)
      => (roughly 0.0 0.001))

(fact "HNR with invalid correlation"
      (nv/hnr-from-correlation 1.0)
      => nil)

(fact "HNR with zero correlation"
      (nv/hnr-from-correlation 0.0)
      => nil)

(fact "Average HNR of analyzed segments"
      (nv/average-hnr
        [{:correlation 0.9}
         {:correlation 0.99}])
      => (roughly 14.7494 0.001))

(fact "Average HNR of empty analysis"
      (nv/average-hnr [])
      => nil)

(fact "Finding the longest consecutive valid period run"
      (nv/longest-valid-cycle-run
        [0.005 0.0051 0.0025
         0.005 0.0049 0.0051 0.005 0.0052]
        200)
      =>
      {:start-index 3
       :periods [0.005 0.0049 0.0051 0.005 0.0052]})


(fact "No valid cycle run with enough periods"
      (nv/longest-valid-cycle-run
        [0.005 0.0025 0.005 0.0025 0.005]
        200)
      => nil)

(fact "Invalid frequency has no cycle run"
      (nv/longest-valid-cycle-run
        [0.005 0.005 0.005 0.005 0.005]
        0)
      => nil)

(fact "Average cycle features"
      (nv/average-cycle-features
        [{:jitter 2.0
          :shimmer 4.0
          :cycle-count 20}

         {:jitter 4.0
          :shimmer 6.0
          :cycle-count 18}])

      => {:mean-jitter 3.0
          :mean-shimmer 5.0
          :analyzed-segments 2
          :total-cycles 38})


(fact "Average cycle features of an empty analysis"
      (nv/average-cycle-features [])
      => nil)

(fact "Cycle analysis coverage"
      (nv/cycle-analysis-coverage
        10
        [{:jitter 1.0}
         {:jitter 2.0}
         {:jitter 3.0}])
      => (roughly 30.0 0.001))


(fact "Cycle analysis coverage of empty signal"
      (nv/cycle-analysis-coverage 0 [])
      => 0.0)


(fact "Cycle analysis coverage without valid segments"
      (nv/cycle-analysis-coverage 10 [])
      => 0.0)