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
  [["QUERY count" "8"]
   ["QUERY" (str "Alpha; 2002; drama; 8.60; 130\n"
                 "Bravo; 1998; drama; 8.00; 113\n"
                 "Charlie; 2000; comedy; 8.60; 104\n"
                 "Delta; 2007; action; 8.00; 115\n"
                 "Echo; 2019; thriller; 7.40; 131\n"
                 "Foxtrot; 2015; drama; 7.70; 112\n"
                 "Golf; 2016; drama; 7.50; 145\n"
                 "Hotel; 2024; drama; 8.20; 137")]
   ["QUERY limit 3 | select title"
    (str "Alpha\n"
         "Bravo\n"
         "Charlie")]
   ["QUERY where title = \"Golf\"" "Golf; 2016; drama; 7.50; 145"]
   ["QUERY where title = \"Alpha\" | select year, title"
    "2002; Alpha"]
   ["QUERY order by year | limit 3 | select title, year"
    (str "Bravo; 1998\n"
         "Charlie; 2000\n"
         "Alpha; 2002")]
   ["QUERY order by rating desc | select title, rating"
    (str "Alpha; 8.60\n"
         "Charlie; 8.60\n"
         "Hotel; 8.20\n"
         "Bravo; 8.00\n"
         "Delta; 8.00\n"
         "Foxtrot; 7.70\n"
         "Golf; 7.50\n"
         "Echo; 7.40")]
   ["QUERY order by rating | select title, rating"
    (str "Echo; 7.40\n"
         "Golf; 7.50\n"
         "Foxtrot; 7.70\n"
         "Bravo; 8.00\n"
         "Delta; 8.00\n"
         "Hotel; 8.20\n"
         "Alpha; 8.60\n"
         "Charlie; 8.60")]
   ["QUERY where (genre = \"action\" or genre = \"thriller\") and not year < 2010 | select title"
    "Echo"]
   ["QUERY where genre = \"action\" or genre = \"thriller\" and year < 2010 | select title"
    "Delta"]
   ["QUERY where rating = 8 | select title"
    (str "Bravo\nDelta")]
   ["QUERY where rating != 8.6 | count" "6"]
   ["QUERY where not rating >= 8 | select title"
    (str "Echo\nFoxtrot\nGolf")]
   ["QUERY sum duration" "987"]
   ["QUERY sum rating" "64.00"]
   ["QUERY avg rating" "8.00"]
   ["QUERY group by genre with avg duration"
    (str "action; 115.00\ncomedy; 104.00\ndrama; 127.40\nthriller; 131.00")]
   ["QUERY group by genre with sum duration"
    (str "action; 115\ncomedy; 104\ndrama; 637\nthriller; 131")]
   ["QUERY group by rating with count"
    (str "7.40; 1\n7.50; 1\n7.70; 1\n8.00; 2\n8.20; 1\n8.60; 2")]
   ["QUERY where year >= 2010 | group by genre with count"
    (str "drama; 3\nthriller; 1")]
   ["QUERY where year > 3000 | count" "0"]
   ["QUERY where year > 3000 | sum duration" "0"]
   ["QUERY where year > 3000 | avg rating" "0.00"]
   ["QUERY where year > 3000" "(empty)"]
   ["QUERY where year > 3000 | group by genre with count" "(empty)"]
   ["QUERY where director = \"x\" or studio = \"y\"" :error]
   ["QUERY select title, country, language" :error]
   ["QUERY where year = \"x\" and country = \"BR\" | sum title" :error]
   ["QUERY order by director" :error]
   ["QUERY sum title" :error]
   ["QUERY |" :error]
   ["QUERY fly" :error]
   ["QUERY where title contains \"the\"" :error]
   ["QUERY skip 2" :error]
   ["QUERY limit abc" :error]
   ["QUERY count | limit 2" :error]
   ["QUERY select title | where year > 2000" :error]
   ["QUERY select title | count" :error]
   ["QUERY minimum year" :error]
   ["QUERY where (year > 2000" :error]
   ["QUERY order year" :error]
   ["QUERY group by genre" :error]
   ["QUERY where year >" :error]
   ["" :error]
   ["query count" :error]
   ["UNKNOWN_COMMAND" :error]
   ["QUERY count" "8"]
   ["EXIT" ""]])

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

(defn- run-session [input]
  (with-out-str
    (with-in-str input
      (cli/-main *csv-path*))))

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
  (let [output (run-session (str "QUERY where director = \"x\"\n"
                                 "QUERY avg rating\n"
                                 "EXIT\n"))]
    (is (str/starts-with? output "> "))
    (is (re-find #"ERROR:.*director" output))
    (is (re-find #"8\.00" output))
    (is (str/ends-with? output "> "))))

(deftest session-ends-at-end-of-input
  (let [output (run-session "QUERY count\n")]
    (is (= 2 (count (re-seq #"> " output))))
    (is (str/ends-with? output "8\n> "))))

(deftest query-battery-is-covered-in-process
  (let [input (str (str/join "\n" (map first battery-cases)) "\n")
        output (run-session input)
        blocks (session-blocks output)]
    (is (= (count battery-cases) (count blocks)))
    (doseq [[[command expected] block] (map vector battery-cases blocks)]
      (testing (pr-str command)
        (is (if (= :error expected)
              (str/starts-with? block "ERROR:")
              (= expected block)))))
    (is (re-find #"ERROR:.*director" output))
    (is (re-find #"ERROR:.*country" output))
    (is (re-find #"ERROR:.*year" output))
    (is (re-find #"ERROR: blank line" output))
    (is (re-find #"ERROR: unknown command" output))))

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
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" *csv-path*]
                                                   "EXIT\n")]
    (is (zero? exit-code))
    (is (str/starts-with? output "> "))
    (is (= 1 (count (re-seq #"> " output))))))
