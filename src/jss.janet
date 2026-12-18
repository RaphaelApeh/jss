# A small RSS 2.0 parser and serializer written in pure Janet.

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

(defn- tag-end
  "Index of the next '>' that is not inside a quoted value, or nil."
  [s start]
  (var q nil)
  (var i start)
  (while (< i (length s))
    (def b (get s i))
    (cond
      q (when (= b q) (set q nil))
      (or (= b 34) (= b 39)) (set q b)
      (= b 62) (break))
    (++ i))
  (if (< i (length s)) i nil))

(def- entities
  {"lt" "<" "gt" ">" "quot" "\"" "apos" "'" "amp" "&"})

(defn- utf8 [cp]
  (cond
    (< cp 0x80) (string/from-bytes cp)
    (< cp 0x800) (string/from-bytes
                   (bor 0xC0 (brshift cp 6))
                   (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (string/from-bytes
                     (bor 0xE0 (brshift cp 12))
                     (bor 0x80 (band (brshift cp 6) 0x3F))
                     (bor 0x80 (band cp 0x3F)))
    (string/from-bytes
      (bor 0xF0 (brshift cp 18))
      (bor 0x80 (band (brshift cp 12) 0x3F))
      (bor 0x80 (band (brshift cp 6) 0x3F))
      (bor 0x80 (band cp 0x3F)))))

(defn- decode-ref
  "Decode the text between '&' and ';'. Returns nil if unknown."
  [ref]
  (if (string/has-prefix? "#" ref)
    (do
      (def hex? (string/has-prefix? "#x" ref))
      (def digits (string/slice ref (if hex? 2 1)))
      (def allowed (if hex? "0123456789abcdefABCDEF" "0123456789"))
      (when (and (not (empty? digits))
                 (string/check-set allowed digits))
        (def cp (scan-number (if hex? (string "0x" digits) digits)))
        (when (<= cp 0x10FFFF) (utf8 cp))))
    (get entities ref)))

(defn- xml-decode
  "Decode predefined and numeric references in a single pass."
  [s]
  (def out @"")
  (var i 0)
  (while (< i (length s))
    (def semi (and (= (get s i) 38) (string/find ";" s i)))
    (def decoded (and semi (decode-ref (string/slice s (+ i 1) semi))))
    (if decoded
      (do
        (buffer/push-string out decoded)
        (set i (+ semi 1)))
      (do
        (buffer/push-byte out (get s i))
        (++ i))))
  (string out))

(defn- parse-start-tag [raw]
  # raw excludes < and >
  (var i (skip-space raw 0))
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
          (def q (get raw i))
          (when (not (or (= q 34) (= q 39)))
            (error "attribute values must be quoted"))
          (++ i)
          (set j i)
          (while (and (< j (length raw)) (not= (get raw j) q)) (++ j))
          (when (>= j (length raw)) (error "unterminated attribute value"))
          (put attrs key (xml-decode (string/slice raw i j)))
          (set i (+ j 1))))))
  {:name name :attrs attrs})

(defn- make-node [name attrs]
  {:name name :attrs attrs :children @[] :text @[]})

(defn- parse-xml [xml]
  (def root (make-node "#document" @{}))
  (def stack @[root])
  (def len (length xml))
  (var i 0)
  (while (< i len)
    (def current (last stack))
    (cond
      # character data
      (not= (get xml i) 60)
      (do
        (def end (or (string/find "<" xml i) len))
        (array/push (current :text) (xml-decode (string/slice xml i end)))
        (set i end))

      (starts-at? xml i "<!--")
      (do
        (def end (string/find "-->" xml (+ i 4)))
        (unless end (error "unterminated XML comment"))
        (set i (+ end 3)))

      (starts-at? xml i "<![CDATA[")
      (do
        (def end (string/find "]]>" xml (+ i 9)))
        (unless end (error "unterminated CDATA section"))
        (array/push (current :text) (string/slice xml (+ i 9) end))
        (set i (+ end 3)))

      (starts-at? xml i "<?")
      (do
        (def end (string/find "?>" xml (+ i 2)))
        (unless end (error "unterminated processing instruction"))
        (set i (+ end 2)))

      (starts-at? xml i "<!DOCTYPE")
      (error "DOCTYPE declarations are not supported")

      (starts-at? xml i "</")
      (do
        (def end (tag-end xml (+ i 2)))
        (unless end (error "unterminated closing tag"))
        (def name (string/trim (string/slice xml (+ i 2) end)))
        (unless (> (length stack) 1)
          (errorf "unexpected closing tag: %q" name))
        (unless (= name (current :name))
          (errorf "mismatched closing tag: expected </%s>, got </%s>"
                  (current :name) name))
        (array/pop stack)
        (set i (+ end 1)))

      # start tag
      (do
        (def end (tag-end xml (+ i 1)))
        (unless end (error "unterminated start tag"))
        (def raw (string/trimr (string/slice xml (+ i 1) end)))
        (def self-close? (string/has-suffix? "/" raw))
        (def parsed (parse-start-tag raw))
        (def node (make-node (parsed :name) (parsed :attrs)))
        (array/push (current :children) node)
        (unless self-close? (array/push stack node))
        (set i (+ end 1)))))

  (unless (= (length stack) 1)
    (errorf "unclosed element: <%s>" ((last stack) :name)))
  (unless (= (length (root :children)) 1)
    (error "document must contain exactly one root element"))
  (first (root :children)))

(defn- local-name [name]
  (def colon (string/find ":" name))
  (if colon (string/slice name (+ colon 1)) name))

# Names are matched exactly, so <atom:link> or <media:title>
# can't shadow the plain RSS <link> and <title>.
(defn- child-nodes [node name]
  (filter |(= ($ :name) name) (node :children)))

(defn- child [node name]
  (first (child-nodes node name)))

(defn- node-text [node]
  (if node (string/trim (string/join (node :text))) nil))

(defn- optional-value [node name]
  (def v (node-text (child node name)))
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
  (def result
    @{:title (optional-value node "title")
      :link (optional-value node "link")
      :description (optional-value node "description")
      :author (optional-value node "author")
      :guid (optional-value node "guid")
      :comments (optional-value node "comments")
      :published (optional-value node "pubDate")
      :categories (map parse-category (child-nodes node "category"))
      :enclosures (map parse-enclosure (child-nodes node "enclosure"))})
  (def creator (or (optional-value node "dc:creator")
                   (optional-value node "author")))
  (when creator (put result :creator creator))
  (def content (child node "content:encoded"))
  (when content (put result :content (node-text content)))
  result)

(defn- parse-channel [node]
  @{:title (optional-value node "title")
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
    :categories (map parse-category (child-nodes node "category"))
    :items (map parse-item (child-nodes node "item"))})

(defn feed-parse
  "Parse an RSS 2.0 XML string or buffer into a table."
  [src &opt flag]
  (var content "")
  (var file-flag-set (var txt-flag-set false))
  (when flag
    (set file-flag-set (string/check-set flag :file))
    (set txt-flag-set (string/check-set flag :txt)))
    # TODO: add a :http to parse from url
  (when file-flag-set
    (set content (slurp src)))
  (when txt-flag-set
    (set content src))
  (if-not flag
    (set content src))
  (assert (not= (length content) 0))
  (unless (bytes? content) (error "expected a string or buffer"))
  (def root (parse-xml (string content)))
  (when (not= (local-name (root :name)) "rss")
    (error (string "expected <rss> root, got <" (root :name) ">")))
  (def version (get (root :attrs) "version"))
  (when (and version (not= version "2.0"))
    (error (string "unsupported RSS version: " version)))
  (def channel (child root "channel"))
  (unless channel (error "RSS document has no <channel> element"))
  (def feed (parse-channel channel))
  (put feed :type :rss)
  (put feed :version (or version "2.0"))
  feed)