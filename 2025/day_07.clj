(ns day_07
  (:require [clojure.string :as str]))

(defn parse [content]
  (->> (str/split-lines content)
       #_(mapv #(str/split % #""))
       (mapv #(mapv {\. 0 \S 1 \^ \^} %))))

(defn solve-part-1 [file]
  (->> (slurp file)
       (parse)))

(->> (solve-part-1 "day_07_test.txt")
     (mapv prn))

;(println "🧪 Part 1 (Test):" (solve-part-1 "day_07_test.txt"))
;(println "🧪 Part 1 (Real):" (solve-part-1 "day_07_input.txt"))

(defn solve-part-2 [file]
  (->> (slurp file)))

;(println "🧪 Part 2 (Test):" (solve-part-2 "day_07_test.txt"))
;(println "🧪 Part 2 (Real):" (solve-part-2 "day_07_input.txt"))
;

;(prn (mapv {\. 0 \S 1 \# 3} "...S.#."))
