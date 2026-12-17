(import ./src/jss :as jss)


(defn main [& args]
    (jss/from-file "feed.xml")    
    )