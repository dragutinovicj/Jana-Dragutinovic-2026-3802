(defproject neurovoice "0.1.0-SNAPSHOT"
  :description "NeuroVoice - Aplikacija za analizu glasovnih signala"
  :license {:name "EPL-2.0 OR GPL-2.0-or-later WITH Classpath-exception-2.0"
            :url "https://www.eclipse.org/legal/epl-2.0/"}
  :dependencies [[org.clojure/clojure "1.12.2"]
                 [org.clojure/data.csv "1.1.1"]

                 [uncomplicate/deep-diamond "0.47.1"]
                 [org.bytedeco/dnnl "3.13-1.5.14"]
                 [org.bytedeco/dnnl "3.13-1.5.14"
                  :classifier "linux-x86_64"]

                 [org.bytedeco/opencl "3.1-1.5.14"]
                 [org.bytedeco/opencl-platform "3.1-1.5.14"]
                 [org.bytedeco/opencl "3.1-1.5.14"
                  :classifier "linux-x86_64"]

                 [org.bytedeco/openblas "0.3.34-1.5.14"]
                 [org.bytedeco/openblas "0.3.34-1.5.14"
                  :classifier "linux-x86_64"]

                 [org.bytedeco/mkl-platform-redist "2026.1-1.5.14"]
                 [org.bytedeco/mkl "2026.1-1.5.14"]

                 [org.bytedeco/mkl "2026.1-1.5.14"
                  :classifier "linux-x86_64"]

                 [org.bytedeco/mkl "2026.1-1.5.14"
                  :classifier "linux-x86_64-redist"]]
  :main neurovoice.core
  :profiles {:dev
             {:dependencies [[midje "1.10.10"]]
              :plugins [[lein-midje "3.2.1"]]}}
  :repl-options {:init-ns neurovoice.core})