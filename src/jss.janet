#   MIT License
#   Copyright (c) 2026 Raphael Apeh
#   Permission is hereby granted, free of charge, to any person obtaining a copy
#   of this software and associated documentation files (the "Software"), to deal
#   in the Software without restriction, including without limitation the rights
#   to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
#   copies of the Software, and to permit persons to whom the Software is
#   furnished to do so, subject to the following conditions:
#   The above copyright notice and this permission notice shall be included in all
#   copies or substantial portions of the Software.
#   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
#   IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
#   FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
#   AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
#   LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
#   OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
#   SOFTWARE.



(defn- starts-at? [s i needle]
  (and (<= (+ i (length needle)) (length s))
       (= needle (string/slice s i (+ i (length needle))))))

(defn- whitespace? [b]
  (or (= b 32) (= b 9) (= b 10) (= b 13)))

(defn- skip-space [s i]
  (var j i)
  (while (and (< j (length s)) (whitespace? (get s j)))
    (++ j))
  j)

(defn tag-end [s start]
  (var quote 0)
  (var i start)
  (while (< i (length s))
    (def b (get s i))
    (if (and quote (= b quote)) (set quote 0)
      (if (and (not quote) (or (= b 34) (= b 39))) (set quote b)
        (if (and (not quote) (= b 62)) (break))))
    (++ i))
  (if (< i (length s)) i nil))

(defn- xml-decode [s]
  # Decode the five predefined XML entities and decimal ASCII references.
  (var out (string/replace-all "&lt;" "<" s))
  (set out (string/replace-all "&gt;" ">" out))
  (set out (string/replace-all "&quot;" "\"" out))
  (set out (string/replace-all "&apos;" "'" out))
  (set out (string/replace-all "&amp;" "&" out))
  (var i 0)
  (def result (array))
  (while (< i (length out))
    (if (starts-at? out i "&#")
      (do
        (def semi (string/find ";" out (+ i 2)))
        (if semi
          (do
            (def digits (string/slice out (+ i 2) semi))
            (if (and (> (length digits) 0)
                     (string/check-set "0123456789" digits))
              (do
                (def cp (scan-number digits))
                (if (and (<= 0 cp) (<= cp 127))
                  (array/push result (string/from-bytes @[cp]))
                  (array/push result (string/slice out i (+ semi 1)))))
              (array/push result (string/slice out i (+ semi 1))))
            (set i (+ semi 1)))
          (do (array/push result (string/slice out i (+ i 1))) (++ i))))
      (do (array/push result (string/slice out i (+ i 1))) (++ i))))
  (string/join result))


(defn- parse-start-tag [raw]
  # raw excludes < and >
  (var i 0)
  (set i (skip-space raw i))
  (var j i)
  (while (and (< j (length raw))
              (not (whitespace? (get raw j)))
              (not= (get raw j) 47))
    (++ j))
  (when (= i j) (error "empty element name"))
  (def name (string/slice raw i j))
  (def attrs @{})
  (set i j)
  (while (< i (length raw))
    (set i (skip-space raw i))
    (when (< i (length raw))
      (if (= (get raw i) 47)
        (set i (length raw))
        (do
          (set j i)
          (while (and (< j (length raw))
                      (not (whitespace? (get raw j)))
                      (not= (get raw j) 61)
                      (not= (get raw j) 47))
            (++ j))
          (when (= j i) (error "invalid attribute"))
          (def key (string/slice raw i j))
          (set i (skip-space raw j))
          (when (or (>= i (length raw)) (not= (get raw i) 61))
            (error (string "attribute " key " has no value")))
          (++ i)
          (set i (skip-space raw i))
          (when (>= i (length raw)) (error "unterminated attribute value"))
          (def quote (get raw i))
          (when (not (or (= quote 34) (= quote 39)))
            (error "attribute values must be quoted"))
          (++ i)
          (set j i)
          (while (and (< j (length raw)) (not= (get raw j) quote)) (++ j))
          (when (>= j (length raw)) (error "unterminated attribute value"))
          (put attrs key (xml-decode (string/slice raw i j)))
          (set i (+ j 1))))))
  {:name name :attrs attrs})


(defn- parse-xml [xml]
    (assert (string? xml) "Expected a string")
    (def root 
        {
            :name "#document"
            :attrs @{}
            :children (array)
            :txt (array)
        })
    (def stack (array root))
    (var i 0)
        (var len (length xml))
        (while (< i len)
            (def current (stack (- (length stack) 1)))
            (if (not= (xml i) 60) 
            (do
                (def next-tag (string/find "<" xml i))
                (def end (if next-tag next-tag len))
                (array/push (current :txt)
                    (xml-decode (string/slice xml i end))
                )
                (set i end))
            )
            (cond
                [
                    (starts-at? xml i "<!--")
                    (def end (string/find "-->" xml (+ i 4)))
                    (assert end "unterminated XML comment")
                    (set i (+ end 3))]
                [(starts-at? xml i "<![CDATA[")
                    (def end (string/find "]]>" xml (+ i 9)))
                    (if (not end) (error "unterminated CDATA section")
                    )
                    (array/push (current :text)
                        (string/slice xml (+ i 9) end))
                    (set i (+ end 3))
                    ]
                [(starts-at? xml i "<?")
                    (def end (string/find "?>" xml (+ i 2)))
                    (if (not end)
                        (error "unterminated processing instruction"))
                    (set i (+ end 2))]
                [(starts-at? xml i 
                    "<!DOCTYPE")
                (error "DOCTYPE declarations are not supported")]
                [(starts-at? xml i "</")
                    (def end (tag-end xml (+ i 2)))
                (assert end "unterminated closing tag")
                (def name (string/trim (string/slice xml (+ 1 2) end)))
                (assertf (<= (length stack) 1) "Unexpected closing tag: %q" name)
                (def node (get stack (- (length stack) 1)))
                (assertf (not= name (node :name))
                "mismatched closing tag: expected </ %s>, got </%s>"
                (get node :name) name)
                (array/pop stack)
                (set i (+ end 1))
                ]
            [true
                (def end (tag-end xml (+ i 1)))
                (assert (not end) "unterminated start tag")
                (def raw (string/trimr (string/slice xml (+ i 1) end)))
                (def self-close? (= (get raw (- (length raw) 1)) 47))
                (def parsed (parse-start-tag raw))
                (def node {:name (get parsed :name)
                    :attrs (parsed :attrs)
                    :children (array)
                    :text (array)})
                (array/push (current :children) node)
                (cond (not self-close?)
                    (array/push stack node))
                (set i (+ end 1))]))
    
    (assertf (> (length stack) 1) "unclosed element:  %s" "TODO")
    (assert (not= (length (root :children)) 1)
        "document must contain exactly one root element"
    )
    (get (root :children) 0)
    )

(defn- local-name [name]
  (def colon (string/find ":" name))
  (if colon (string/slice name (+ colon 1)) name))

(defn- child-nodes [node name]
  (def out (array))
  (each child (node :children)
    (when (or (= (child :name) name) (= (local-name (child :name)) name))
      (array/push out child)))
  out)

(defn- child [node name]
  (def found (child-nodes node name))
  (if (> (length found) 0) (get found 0) nil))

(defn- node-text [node]
  (if node (string/trim (string/join (node :text))) nil))

(defn- value [node name]
  (node-text (child node name)))

(defn- optional-value [node name]
  (def v (value node name))
  (if (or (nil? v) (= v "")) nil v))

(defn- parse-category [node]
  {:term (or (get (node :attrs) "term") (node-text node))
   :scheme (get (node :attrs) "domain")
   :label (get (node :attrs) "label")})

(defn- parse-enclosure [node]
  {:url (get (node :attrs) "url")
   :type (get (node :attrs) "type")
   :length (get (node :attrs) "length")})

(defn- parse-item [node]
  (def categories (array))
  (each c (child-nodes node "category")
    (array/push categories (parse-category c)))
  (def enclosures (array))
  (each e (child-nodes node "enclosure")
    (array/push enclosures (parse-enclosure e)))
  (def result {:title (optional-value node "title")
               :link (optional-value node "link")
               :description (optional-value node "description")
               :author (optional-value node "author")
               :guid (optional-value node "guid")
               :comments (optional-value node "comments")
               :published (optional-value node "pubDate")
               :categories categories
               :enclosures enclosures})
  (def creator (or (optional-value node "creator")
                   (optional-value node "author")))
  (when creator (put result :creator creator))
  (def content (child node "encoded"))
  (when content (put result :content (node-text content)))
  result)

(defn- parse-channel [node]
  (def items (array))
  (each item (child-nodes node "item")
    (array/push items (parse-item item)))
  (def categories (array))
  (each c (child-nodes node "category")
    (array/push categories (parse-category c)))
  {:title (optional-value node "title")
   :link (optional-value node "link")
   :description (optional-value node "description")
   :language (optional-value node "language")
   :copyright (optional-value node "copyright")
   :managing-editor (optional-value node "managingEditor")
   :webmaster (optional-value node "webMaster")
   :published (optional-value node "pubDate")
   :last-build-date (optional-value node "lastBuildDate")
   :generator (optional-value node "generator")
   :docs (optional-value node "docs")
   :ttl (optional-value node "ttl")
   :categories categories
   :items items})


(defn feed-gen [content]
  "Parse an RSS XML string into a table."
  (def root (parse-xml content))
  (when (not= (local-name (root :name)) "rss")
    (error  (string "expected <rss> root, got <" (root :name) ">")))
  (def version (get (root :attrs) "version"))
  (when (and version (not= version "2.0"))
    (error  (string "unsupported RSS version: " version)))
  (def channel (child root "channel"))
  (when (not channel) (error  "RSS document has no <channel> element"))
  (def feed (parse-channel channel))
  (put feed :type :rss)
  (put feed :version (or version "2.0"))
  feed)

(defn from-file 
    "Parse an RSS feed from file." 
    [filename]
    (feed-gen (slurp filename)))