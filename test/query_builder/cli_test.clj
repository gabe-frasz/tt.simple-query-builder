(ns query-builder.cli-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.string :as str]
            [query-builder.cli :as cli]))

(def ^:private movies-csv
  (str "title:text;year:integer;genre:text;rating:decimal;duration:integer\n"
       "Alpha;2002;drama;8.6;130\n"
       "Bravo;1998;drama;8.0;113\n"
       "Charlie;2000;comedy;8.6;104\n"
       "Delta;2007;action;8.0;115\n"
       "Echo;2019;thriller;7.4;131\n"
       "Foxtrot;2015;drama;7.7;112\n"
       "Golf;2016;drama;7.5;145\n"
       "Hotel;2024;drama;8.2;137"))

(def ^:private battery-cases
  [["count" "8"]
   ["" :ignored]
   ["   " :ignored]
   ["where rating >= 0" (str "Alpha; 2002; drama; 8.60; 130\n"
                             "Bravo; 1998; drama; 8.00; 113\n"
                             "Charlie; 2000; comedy; 8.60; 104\n"
                             "Delta; 2007; action; 8.00; 115\n"
                             "Echo; 2019; thriller; 7.40; 131\n"
                             "Foxtrot; 2015; drama; 7.70; 112\n"
                             "Golf; 2016; drama; 7.50; 145\n"
                             "Hotel; 2024; drama; 8.20; 137")]
   ["limit 3 | select title"
    (str "Alpha\n"
         "Bravo\n"
         "Charlie")]
   ["where title = \"Golf\"" "Golf; 2016; drama; 7.50; 145"]
   ["where title = \"Alpha\" | select year, title"
    "2002; Alpha"]
   ["order by year | limit 3 | select title, year"
    (str "Bravo; 1998\n"
         "Charlie; 2000\n"
         "Alpha; 2002")]
   ["order by rating desc | select title, rating"
    (str "Alpha; 8.60\n"
         "Charlie; 8.60\n"
         "Hotel; 8.20\n"
         "Bravo; 8.00\n"
         "Delta; 8.00\n"
         "Foxtrot; 7.70\n"
         "Golf; 7.50\n"
         "Echo; 7.40")]
   ["order by rating | select title, rating"
    (str "Echo; 7.40\n"
         "Golf; 7.50\n"
         "Foxtrot; 7.70\n"
         "Bravo; 8.00\n"
         "Delta; 8.00\n"
         "Hotel; 8.20\n"
         "Alpha; 8.60\n"
         "Charlie; 8.60")]
   ["where (genre = \"action\" or genre = \"thriller\") and not year < 2010 | select title"
    "Echo"]
   ["where genre = \"action\" or genre = \"thriller\" and year < 2010 | select title"
    "Delta"]
   ["where rating = 8 | select title"
    (str "Bravo\nDelta")]
   ["where rating != 8.6 | count" "6"]
   ["where not rating >= 8 | select title"
    (str "Echo\nFoxtrot\nGolf")]
   ["sum duration" "987"]
   ["sum rating" "64.00"]
   ["avg rating" "8.00"]
   ["group by genre with avg duration"
    (str "action; 115.00\ncomedy; 104.00\ndrama; 127.40\nthriller; 131.00")]
   ["group by genre with sum duration"
    (str "action; 115\ncomedy; 104\ndrama; 637\nthriller; 131")]
   ["group by rating with count"
    (str "7.40; 1\n7.50; 1\n7.70; 1\n8.00; 2\n8.20; 1\n8.60; 2")]
   ["where year >= 2010 | group by genre with count"
    (str "drama; 3\nthriller; 1")]
   ["where year > 3000 | count" "0"]
   ["where year > 3000 | sum duration" "0"]
   ["where year > 3000 | avg rating" "0.00"]
   ["where year > 3000" "(empty)"]
   ["where year > 3000 | group by genre with count" "(empty)"]
   ["where director = \"x\" or studio = \"y\"" :error]
   ["select title, country, language" :error]
   ["where year = \"x\" and country = \"BR\" | sum title" :error]
   ["order by director" :error]
   ["sum title" :error]
   ["|" :error]
   ["fly" :error]
   ["where title contains \"the\"" :error]
   ["skip 2" :error]
   ["limit abc" :error]
   ["count | limit 2" :error]
   ["select title | where year > 2000" :error]
   ["select title | count" :error]
   ["minimum year" :error]
   ["where (year > 2000" :error]
   ["order year" :error]
   ["group by genre" :error]
   ["where year >" :error]
   ["query count" :error]
   ["UNKNOWN_COMMAND" :error]
   ["EXIT" :error]
   ["where title = \"a\\b\"" "(empty)"]
   ["\\quit" ""]])

(def ^:dynamic *csv-path* nil)

(defn- temporary-csv [content]
  (let [file (java.io.File/createTempFile "query-builder-cli-" ".csv")]
    (spit file content)
    file))

(use-fixtures :once
  (fn [run-tests]
    (let [file (temporary-csv movies-csv)]
      (try
        (binding [*csv-path* (.getAbsolutePath file)]
          (run-tests))
        (finally
          (.delete file))))))

(defn- run-cli
  "Runs the CLI in-process and returns its stdout, stderr and exit code."
  [args input]
  (let [out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        exit-code (binding [*out* out *err* err]
                    (with-in-str input
                      (cli/run args)))]
    {:stdout (str out) :stderr (str err) :exit-code exit-code}))

(defn- run-session [input]
  (:stdout (run-cli [*csv-path*] input)))

(defn- session-blocks [output]
  (mapv str/trim-newline (rest (str/split output #"> " -1))))

(defn- run-subprocess [args input]
  (let [process (.start
                 (doto (ProcessBuilder. args)
                   (.directory (java.io.File. "."))
                   (.redirectErrorStream true)))
        read-output (future (slurp (.getInputStream process)))]
    (with-open [output (.getOutputStream process)]
      (.write output (.getBytes input java.nio.charset.StandardCharsets/UTF_8)))
    {:output @read-output :exit-code (.waitFor process)}))

(deftest session-executes-query-and-survives-errors
  (let [output (run-session (str "where director = \"x\"\n"
                                 "avg rating\n"))]
    (is (str/starts-with? output "> "))
    (is (re-find #"ERROR:.*director" output))
    (is (re-find #"8\.00" output))
    (is (str/ends-with? output "> "))))

(deftest session-ends-at-end-of-input
  (let [{:keys [stdout exit-code]} (run-cli [*csv-path*] "count\n")]
    (is (zero? exit-code))
    (is (= 2 (count (re-seq #"> " stdout))))
    (is (str/ends-with? stdout "8\n> "))))

(deftest quit-meta-command-ends-the-session
  (let [{:keys [stdout exit-code]} (run-cli [*csv-path*] "count\n\\quit\ncount\n")]
    (is (zero? exit-code))
    (is (= 2 (count (re-seq #"> " stdout))))
    (is (= 1 (count (re-seq #"(?m)^> 8$" stdout))))))

(deftest blank-lines-are-ignored
  (let [output (run-session "\n   \ncount\n\n")]
    (is (not (re-find #"ERROR" output)))
    (is (= 1 (count (re-seq #"8" output))))))

(deftest unknown-meta-commands-report-an-error-and-keep-the-session
  (let [output (run-session "\\foo\ncount\n")]
    (is (str/includes? output "ERROR: unknown meta-command: \\foo"))
    (is (= 1 (count (re-seq #"(?m)^> 8$" output))))))

(deftest meta-commands-are-recognized-only-at-the-start-of-the-line
  (let [output (run-session "  \t\\schema\ncount\n")]
    (is (str/starts-with? (first (session-blocks output)) "ERROR:"))
    (is (not (str/includes? output "title: text")))
    (is (= 1 (count (re-seq #"(?m)^> 8$" output))))))

(deftest help-lists-meta-commands-syntax-and-examples
  (let [output (run-session "\\help\n\\quit\n")]
    (doseq [text ["\\help" "\\schema" "\\quit" "where" "group by" "README"]]
      (is (str/includes? output text) text))
    (is (str/includes?
         output
         "where genre = \"drama\" and rating >= 8 | order by rating desc | limit 3"))
    (is (str/includes? output "group by genre with avg rating"))))

(deftest schema-prints-each-field-in-header-order
  (let [output (run-session "\\schema\n")]
    (is (str/includes? output (str/join "\n" ["title: text"
                                              "year: integer"
                                              "genre: text"
                                              "rating: decimal"
                                              "duration: integer"])))))

(deftest query-battery-is-covered-in-process
  (let [input (str (str/join "\n" (map first battery-cases)) "\n")
        output (run-session input)
        blocks (session-blocks output)]
    (is (= (count battery-cases) (count blocks)))
    (doseq [[[command expected] block] (map vector battery-cases blocks)]
      (testing (pr-str command)
        (is (case expected
              :error (str/starts-with? block "ERROR:")
              :ignored (= "" block)
              (= expected block)))))
    (is (re-find #"ERROR:.*director" output))
    (is (re-find #"ERROR:.*country" output))
    (is (re-find #"ERROR:.*year" output))
    (is (not (re-find #"ERROR: blank line" output)))
    (is (not (re-find #"ERROR: unknown command" output)))))

(deftest help-flag-prints-usage-without-opening-the-session
  (doseq [flag ["-h" "--help"]]
    (let [{:keys [stdout stderr exit-code]} (run-cli [flag] "count\n")]
      (is (zero? exit-code) flag)
      (is (str/starts-with? stdout "Usage:") flag)
      (is (str/includes? stdout "<file.csv>") flag)
      (is (= "" stderr) flag)
      (is (not (re-find #"> " stdout)) flag)
      (is (not (re-find #"8" stdout)) flag))))

(deftest invalid-arguments-fail-without-opening-the-session
  (doseq [args [[] [*csv-path* "extra.csv"]]]
    (let [{:keys [stdout stderr exit-code]} (run-cli args "count\n")]
      (is (pos? exit-code) (pr-str args))
      (is (str/starts-with? stderr "ERROR:") (pr-str args))
      (is (= 1 (count (str/split-lines stderr))) (pr-str args))
      (is (= "" stdout) (pr-str args)))))

(deftest initialization-failure-reports-a-single-error-line
  (let [missing (str "/tmp/query-builder-missing-"
                     (java.util.UUID/randomUUID) ".csv")
        {:keys [stdout stderr exit-code]} (run-cli [missing] "count\n")]
    (is (pos? exit-code))
    (is (str/starts-with? stderr "ERROR:"))
    (is (= 1 (count (str/split-lines stderr))))
    (is (= "" stdout))))

(deftest invalid-initialization-fails-without-opening-the-session
  (let [missing (str "/tmp/query-builder-missing-"
                     (java.util.UUID/randomUUID) ".csv")
        {:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" missing] "")]
    (is (= 1 exit-code))
    (is (str/starts-with? output "ERROR:"))
    (is (= 1 (count (str/split-lines output))))
    (is (not (re-find #"> " output)))
    (is (not (re-find #"(?i)exception|\tat " output))))
  (let [malformed (temporary-csv "name:text\none\n\ntwo")]
    (try
      (let [{:keys [output exit-code]}
            (run-subprocess ["clojure" "-M:run" (.getAbsolutePath malformed)] "")]
        (is (= 1 exit-code))
        (is (str/starts-with? output "ERROR:"))
        (is (= 1 (count (str/split-lines output))))
        (is (not (re-find #"> " output)))
        (is (not (re-find #"(?i)exception|\tat " output))))
      (finally
        (.delete malformed))))
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" "--help"] "")]
    (is (zero? exit-code))
    (is (str/starts-with? output "Usage:"))
    (is (not (re-find #"> " output))))
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run"] "")]
    (is (= 1 exit-code))
    (is (str/starts-with? output "ERROR:"))
    (is (= 1 (count (str/split-lines output))))
    (is (not (re-find #"> " output)))
    (is (not (re-find #"(?i)exception|\tat " output))))
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" *csv-path*]
                                                   "\\quit\n")]
    (is (zero? exit-code))
    (is (str/starts-with? output "> "))
    (is (= 1 (count (re-seq #"> " output)))))
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" *csv-path*] "")]
    (is (zero? exit-code))
    (is (str/starts-with? output "> "))
    (is (not (re-find #"(?i)exception|\tat " output)))))
