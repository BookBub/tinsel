(defproject com.pubmark/tinsel "0.4.1.1"
  :description "Selector-based templates with Hiccup."
  :license {:name "Eclipse Public License 1.0"
            :url "https://www.eclipse.org/legal/epl-v10.html"}
  :dependencies [[org.clojure/clojure "1.8.0"]
                 [hiccup "1.0.5"]
                 [hickory "0.7.0"]]
  :deploy-repositories [["releases" :clojars]
                        ["snapshots" :clojars]])
