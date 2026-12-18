# Jss

A small RSS 2.0 parser and serializer written in pure Janet.

## Usage

```janet
(import jss)

(def feed (jss/feed-parse "feed.xml" :file))

# title
(get feed :title)
# description
(get feed :description)
# items
(each item (get feed :items)
  (print (item :title))
  (print (item :link)))

```

Or parse from a string directly:

```janet
(def feed (jss/feed-parse "<?xml version="1.0"?>..." :txt))
```

## Normalized item

Items contain `:title`, `:link`, `:description`, `:author`, `:guid`, `:comments`, `:published`, `:categories`, and `:enclosures`. Namespaced `content:encoded` is exposed as `:content`; `dc:creator` is exposed as `:creator`.

## Run tests

```sh
make test
```