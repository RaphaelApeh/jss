
(defn- main [& args]
    (def rng (math/rng 123))
    (def random (math/rng-int rng 100))

    (while true
        (prin "Enter number: ")
        (var user-input (getline))
        (var user-input (scan-number (string/trimr user-input)))
        (if (< random user-input)
            (print "Too High")
        )
        (if (> random user-input)
            (print "Too Low")
        )
        (cond (= random user-input)
            (break)
        )
    )
    (printf "match %q" random)
)