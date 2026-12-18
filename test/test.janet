(import ../src/jss :as "jss")

(defn- assert-eq [x y]
    (assert (= x y))    
    )

(defn- assert-not-eq [x y]
    (assert (not= x y))    
    )

(defn- test-feed-file [&]
    (def feed (jss/feed-parse "./feed.xml" :file))
    (assert (truthy? feed))
    (assert-eq (get feed :title) "Example & Blog")
    (each item (get feed :items)
        (assert-eq (item :title) "Hello World")
        (assert-eq (item :description) "First <post>")
    ))


(test-feed-file)

(pp "All tests passed.")