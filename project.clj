(defproject rolling-stones "2.1.0"
  :description "rolling-stones is a Clojure interface for satisfaction and constraint solving"
  :url "https://github.com/Engelberg/rolling-stones"
  :license {:name "Eclipse Public License"
            :url "http://www.eclipse.org/legal/epl-v10.html"}
  :java-source-paths ["java"]
  :javac-options ["--release" "8"]
  :prep-tasks ["javac" "compile"]
  :dependencies [[org.clojure/clojure "1.12.8"]
                 [better-cond "2.1.0"]
                 [org.ow2.sat4j/org.ow2.sat4j.core "2.3.6"]
                 [org.ow2.sat4j/org.ow2.sat4j.pb "2.3.6"]])
