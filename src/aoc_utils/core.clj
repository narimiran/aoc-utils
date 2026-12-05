(ns aoc-utils.core
  (:require [clojure.data.int-map :as i]
            [clojure.data.priority-map :refer [priority-map]]
            [clojure.math :as math]
            [clojure.string :as str])
  (:import [java.util ArrayList HashMap HashSet]))



;; ## Reading input files

(defn read-input
  "Read the contents of an input file.

  Assumes:

  - inputs are in the sibling `../inputs` directory
  - inputs have `.txt` extension
  - if passing a single digit as a parameter, it zero-pads it"
  [file]
  (let [filename (if (int? file)
                   (format "%02d" file)
                   file)]
    (str/trim-newline (slurp (str "../inputs/" filename ".txt")))))




;; ## Input parsing

(defn integers
  "Extracts all integers from a string.

  It can ignore `-` if you pass `false` as a second argument, useful e.g. for
  ranges like `23-45`.
  You can pass a custom character as a third argument, denoting a negative number,
  e.g. `\\L`."
  ([^String s] (integers s true))
  ([^String s negative?] (integers s negative? \-))
  ([^String s negative? ^Character neg-char]
   (let [len (.length s)]
     (loop [i 0
            n 0
            minus? false
            nr? false
            acc (transient [])]
       (if (= i len)
         (persistent! (cond-> acc
                        nr?  (conj! (if minus? (- n) n))))
         (let [c (.charAt s i)
               d (Character/digit c 10)]
           (if (neg? d)
             (let [acc' (cond-> acc
                          nr? (conj! (if minus? (- n) n)))
                   minus?' (and negative?
                                (= neg-char c)
                                (< (inc i) len)
                                (Character/isDigit (.charAt s (inc i))))]
               (recur (inc i) 0 minus?' false acc'))
             (recur (inc i) (+ (* 10 n) d) minus? true acc))))))))


(defn string->digits
  "Extracts digits from a string.
  Ignores non-digit characters."
  [^String s]
  (let [n (.length s)]
    (loop [idx 0
           acc (transient [])]
      (if (= idx n) (persistent! acc)
          (let [c (.charAt s idx)]
            (recur (inc idx)
                   (let [d (Character/digit c 10)]
                     (cond-> acc
                       (>= d 0) (conj! d)))))))))


(defn words
  "Split a string into words, based on `word-sep`. If `word-sep` is
  not provided, it splits on (multiple) whitespace."
  ([s] (str/split s #"\s+"))
  ([s word-sep] (str/split s (or word-sep #"\s+"))))

(defn- parser-fn [parse-fn word-sep]
  (case parse-fn
    :int      parse-long
    :ints     integers
    :nats     #(integers % false)
    :digits   string->digits
    :chars    vec
    :words    #(words % word-sep)
    :keywords #(mapv keyword (words % word-sep))
    nil       identity
    parse-fn))

(defn parse-input
  "Parse input string, based on `parse-fn`, which can be a custom
  function or one of the following:

  - `:int` - parse a single integer
  - `:ints` - get all integers
  - `:nats` - get all natural numbers, i.e. ignore the `-` sign
  - `:digits` - extract all single digits
  - `:chars` - make a vector of chars
  - `:words` - make a vector of words
  - `:keywords` - make a vector of keywords"
  [s & [parse-fn word-sep]]
  (let [f (parser-fn parse-fn word-sep)]
    (f s)))


(defn parse-lines
  "Parse each line of `input` by applying `parse-fn` to it.

  We can pass any function as `parse-fn` or use one of the following:

  - `:int` - parse a single integer
  - `:ints` - get all integers
  - `:nats` - get all natural numbers, i.e. ignore the `-` sign
  - `:digits` - extract all single digits
  - `:chars` - make a vector of chars
  - `:words` - make a vector of words
  - `:keywords` - make a vector of keywords"
  [^String input & [parse-fn word-sep]]
  (let [f   (parser-fn parse-fn word-sep)
        len (long (loop [n (.length input)] ; trim trailing newlines
                    (if (and (pos? n) (= \newline (.charAt input (dec n))))
                      (recur (dec n))
                      n)))]
    (loop [start 0
           acc   (transient [])]
      (let [end (.indexOf input "\n" start)]
        (if (or (neg? end) (>= end len))
          (persistent! (conj! acc (f (subs input start len))))
          (recur (inc end) (conj! acc (f (subs input start end)))))))))


(defn parse-paragraphs
  "Split `input` into paragraphs (separated by a blank line).
  Parse each paragraph based on `parse-fn`."
  [^String input & [parse-fn word-sep]]
  (mapv #(parse-lines % parse-fn word-sep)
        (str/split input #"\n\n")))




;; ## Grids

(defn grid-get
  "Get an element in `y` row, `x` col of a vector representation of a grid.

  Returns the specified `default` value on a point which is out of bounds,
  or `nil` if not specified."
  ([grid [x y :as pt]]
   (when-not (nil? pt)
     (grid-get grid x y nil)))
  ([grid pt default]
   ;; Ugly: this arity matches either `[grid [x y] default]` or `[grid x y]`.
   (cond
     (nil? pt)    default
     (vector? pt) (let [[x y] pt]
                    (grid-get grid x y default))
     :else        (grid-get grid pt default nil)))
  ([grid x y default]
   (get (get grid y) x default)))


(defn- create-grid-aux
  "Create a hashmap representation of a grid from a 2D vector."
  [v preds multi]
  (let [h       (count v)
        w       (count (nth v 0))
        hashed? (some? multi)
        mult    (long (or multi 0))
        checks  (mapv (fn [[k v]]
                        [(if (char? k) #(= k %) k)
                         (char? k)
                         v])
                      preds)
        len     (count checks)
        accs    (object-array (repeatedly len #(transient [])))]
    (when (and hashed? (< mult w))
      (throw (ex-info "aoc: too small `multi` for the grid width"
                      {:width w, :multi mult})))
    (dotimes [j h]
      (let [row (nth v j)]
        (dotimes [i w]
          (let [c (nth row i)]
            (loop [idx 0]
              (when (< idx len)
                (let [[test set? _] (nth checks idx)]
                  (if (test c)
                    (let [pos (if hashed? (+ (* j mult) i) [i j])]
                      (aset accs idx (conj! (aget accs idx)
                                            (if set? pos [pos c]))))
                    (recur (inc idx))))))))))
    (let [empty-set (if hashed? (i/int-set) #{})
          empty-map (if hashed? (i/int-map) {})]
      (reduce-kv (fn [acc idx [_ set? kw]]
                   (let [xs (persistent! (aget accs idx))]
                     (update acc kw
                             #(into (or % (if set? empty-set empty-map)) xs))))
                 {:height h, :width w, :size (when (= h w) h)}
                 checks))))

(defn create-grid
  "Create a hashmap representation of a grid from a 2D vector,
  where `preds` is a map from a predicate (set, function, character)
  to its name, e.g. `{\\# :walls}`.

  The resulting hashmap has the following keys:

  - `:height`
  - `:width`
  - `:size` - if height and width are the same, otherwise `nil`
  - each predicate defined in the `preds` parameter:
    - if a predicate was a character, returns a set of points
    - otherwise, returns a map of points to matching characters"
  [v preds] (create-grid-aux v preds nil))

(defn create-hashed-grid
  "Create a hashmap representation of a grid from a 2D vector, where each
  coordinate is represented as `x + multi*y` (default multi: 1000) and
  where `preds` is a map from a predicate (set, function, character)
  to its name, e.g. `{\\# :walls}`.

  The resulting hashmap has the following keys:

  - `:height`
  - `:width`
  - `:size` - if height and width are the same, otherwise `nil`
  - each predicate defined in the `preds` parameter:
    - if a predicate was a character, returns an int-set of point hashes
    - otherwise, returns an int-map of point hashes to matching characters"
  ([v preds] (create-grid-aux v preds 1000))
  ([v preds multi] (create-grid-aux v preds multi)))



(defn show-grid
  "Convert a map/set representation of a grid to a printable string of points."
  [points]
  (if (map? points) (show-grid (set (keys points)))
      (let [x-lim (inc (long (reduce max (map first points))))
            y-lim (inc (long (reduce max (map second points))))]
        (str/join \newline
                  (for [y (range y-lim)]
                    (str/join (for [x (range x-lim)]
                                (if (points [x y])
                                  \█ \space))))))))






;; ### 2D grids

(defn manhattan
  "Manhattan distance of a 2D point or between two 2D points."
  (^long [pt] (manhattan pt [0 0]))
  (^long [[^long x1 ^long y1] [^long x2 ^long y2]]
   (+ (abs (- x1 x2))
      (abs (- y1 y2)))))

(defn pt+
  "Sum of two 2D points."
  [[^long x1 ^long y1] [^long x2 ^long y2]]
  [(+ x1 x2) (+ y1 y2)])

(defn pt-
  "Difference between two 2D points."
  [[^long x1 ^long y1] [^long x2 ^long y2]]
  [(- x1 x2) (- y1 y2)])

(defn pt*
  "Multiply each coordinate of a 2D point by `magnitude`."
  [^long magnitude [^long x ^long y]]
  [(* magnitude x) (* magnitude y)])


(defn left-turn
  "Assumes left-hand coord system (positive y goes down).

  Down -> Right -> Up -> Left."
  [[^long x ^long y]]
  [y (- x)])

(defn right-turn
  "Assumes left-hand coord system (positive y goes down).

  Down -> Left -> Up -> Right."
  [[^long x ^long y]]
  [(- y) x])

(defn inside?
  "Check if a point (x, y) is inside a square/rectangle of a given size."
  ([size [x y]] (inside? size size x y))
  ([size x y]   (inside? size size x y))
  ([^long size-x ^long size-y ^long x ^long y]
   (and (<= 0 x) (< x size-x)
        (<= 0 y) (< y size-y))))



(defn neighbours-4
  "Four neighbours of a 2D point.

  If `pred` is specified, returns only those neighbours that satisfy it."
  ([[^long x ^long y]]
   [[x (dec y)] [(dec x) y] [(inc x) y] [x (inc y)]])
  ([pt pred]
   (filterv pred (neighbours-4 pt))))


(defn diagonals
  "Four diagonal neighbours of a 2D point.

  If `pred` is specified, returns only those neighbours that satisfy it."
  ([[^long x ^long y]]
   (let [x- (dec x), x+ (inc x)
         y- (dec y), y+ (inc y)]
     [[x- y-] [x+ y-] [x- y+] [x+ y+]]))
  ([pt pred]
   (filterv pred (diagonals pt))))


(def offsets-8
  "Eight neighbouring offsets of a 2D point."
  [[-1 -1] [0 -1] [1 -1]
   [-1  0]        [1  0]
   [-1  1] [0  1] [1  1]])


(defn neighbours-8
  "Eight neighbours of a 2D point.

  If `pred` is specified, returns only those neighbours that satisfy it."
  ([[^long x ^long y]]
   (let [x- (dec x), x+ (inc x)
         y- (dec y), y+ (inc y)]
     [[x- y-] [x y-] [x+ y-]
      [x- y]         [x+ y]
      [x- y+] [x y+] [x+ y+]]))
  ([pt pred]
   (filterv pred (neighbours-8 pt))))






;; ### 3D grids

(defn manhattan-3d
  "Manhattan distance of a 3D point or between two 3D points."
  (^long [pt] (manhattan-3d pt [0 0 0]))
  (^long [[^long x1 ^long y1 ^long z1] [^long x2 ^long y2 ^long z2]]
   (+ (abs (- x1 x2))
      (abs (- y1 y2))
      (abs (- z1 z2)))))

(defn pt-3d+
  "Sum of two 3D points."
  [[^long x1 ^long y1 ^long z1]
   [^long x2 ^long y2 ^long z2]]
  [(+ x1 x2) (+ y1 y2) (+ z1 z2)])

(defn pt-3d-
  "Difference between two 3D points."
  [[^long x1 ^long y1 ^long z1]
   [^long x2 ^long y2 ^long z2]]
  [(- x1 x2) (- y1 y2) (- z1 z2)])

(defn pt-3d*
  "Multiply each coordinate of a 3D point by `magnitude`."
  [^long magnitude [^long x ^long y ^long z]]
  [(* magnitude x) (* magnitude y) (* magnitude z)])


(defn neighbours-3d
  "Six neighbours of a 3D point, two in each direction."
  [[^long x ^long y ^long z]]
  [[(dec x) y z] [(inc x) y z]
   [x (dec y) z] [x (inc y) z]
   [x y (dec z)] [x y (inc z)]])

(def offsets-27
  "All 27 offsets of a 3D point (including the point itself)."
  (vec (for [dx [-1 0 1]
             dy [-1 0 1]
             dz [-1 0 1]]
         [dx dy dz])))

(defn neighbours-27
  "All neighbours of a 3D point, including the point itself.

  If `pred` is specified, returns only those neighbours that satisfy it."
  ([pt] (neighbours-27 pt identity))
  ([[^long x ^long y ^long z] pred]
   (into []
         (comp (map (fn [[^long dx ^long dy ^long dz]]
                      [(+ x dx) (+ y dy) (+ z dz)]))
               (filter pred))
         offsets-27)))


(defn inside-3d?
  "Check if a 3D point (x, y, z) is inside a cube of a given size."
  ([size [x y z]] (inside-3d? size x y z))
  ([^long size ^long x ^long y ^long z]
   (and (<= 0 x) (< x size)
        (<= 0 y) (< y size)
        (<= 0 z) (< z size))))






;; ## Graph traversal

(def empty-queue
  "An easier-to-type way to create an empty queue."
  clojure.lang.PersistentQueue/EMPTY)




(defn- neighbours-fn [nb-func nb-num]
  (or nb-func
      (case nb-num
        4 neighbours-4
        8 neighbours-8
        :x diagonals
        (throw (ex-info "aoc: wrong number of neighbours" {:nb-num nb-num})))))


(defn- build-path [current seen]
  (loop [curr current
         path nil]
    (if (or (nil? curr) (= :start curr))
      path
      (recur (first (seen curr)) (conj path curr)))))

(defn- algos [algo start heuristic]
  (case algo
    :dfs {:init (list [start 0])
          :head peek
          :push (fn [q pt cost] (conj q [pt cost]))}
    :bfs {:init (conj empty-queue [start 0])
          :head peek
          :push (fn [q pt cost] (conj q [pt cost]))}
    :dijk {:init (priority-map start 0)
           :head peek
           :push (fn [q pt cost] (assoc q pt cost))}
    :a-star {:init (priority-map [start 0] (heuristic start))
             :head #(first (peek %))
             :push (fn [q pt ^long cost]
                     (assoc q [pt cost] (+ cost (long (heuristic pt)))))}
    (throw (ex-info "aoc: unknown graph algorithm" {:algo algo}))))

(defn- seen-cost [seen pt limit]
  (if-let [[_ cost] (seen pt)]
    cost
    limit))

(def ^:private allowed-result-keys
  #{:all :steps :current :queue :count :seen :costs :path})

(defn traverse
  "General graph traversal function.

  The first argument, `algo`, is one of: `:dfs`, `:bfs`, `:dijk` or `:a-star`.

  The second argument is a map with various (mostly optional) keys.
  At minimum, you need to provide `:start` and `:end` points, and a set of `:walls`.

  Optional keys:

  - `:nb-num` or `:nb-func`: number of neighbours (4 (default), 8 or `:x` for diagonals)
    or a custom function from a point to its neighbours
  - `:nb-cond`: a valid neighbour needs to satisfy this predicate
  - `:size` or `:size-x`+`:size-y`: outer bounds; outside points are skipped
  - `:end-cond`: stop if a point satisfies this predicate (default: `:end`)
  - `:steps-limit`: stop when the steps reach this limit
  - `:cost-fn`: cost function of going from a point to a point (default: 1)
  - `:heuristic`: for A* (default: Manhattan distance to `:end`)
  - `:allow-revisits?`: revisit points (default: false)
  - `:side-effect`: function to be called on every step (it can be `println` for debugging)
  - `:return`: specify a key you're interested in. The available options are:
    `:all :steps :current :queue :count :seen :costs :path` (default: `:all`)

  If `:return` is `:all` the function returns a map with:

  - `:current`: the current point (or `nil` if the queue ran out)
  - `:steps`: number of steps taken
  - `:queue`: the remaining queue
  - `:count`: number of all visited points
  - `:seen`: a function returning a set of all visited points
  - `:costs`: a function returning a map of each point and its cost
  - `:path`: a function returning the path from `:start` to `:current`"
  [algo {:keys [start end walls size size-x size-y
                nb-func nb-num nb-cond end-cond
                cost-fn heuristic steps-limit
                allow-revisits? side-effect
                return]
         :or {nb-num 4
              walls  #{}
              steps-limit 999999
              return :all}}]
  (when-not (allowed-result-keys return)
    (throw (ex-info "aoc: unknown value for return"
                    {:return return , :allowed allowed-result-keys})))
  (let [limit (long steps-limit)
        heuristic (or heuristic
                      (if end
                        (fn [pt] (manhattan pt end))
                        (fn [_] 0)))
        end? (or end-cond #(= end %))
        inbounds? (cond
                    size #(inside? size %)
                    (and size-x size-y) (fn [[x y]] (inside? size-x size-y x y)))
        valid? (fn [pt]
                 (and (or (nil? inbounds?) (inbounds? pt))
                      (not (walls pt))
                      (or (nil? nb-cond) (nb-cond pt))))
        nb-fn (neighbours-fn nb-func nb-num)
        {:keys [init head push]} (algos algo start heuristic)]
    (loop [queue init
           seen {start [:start 0]}]
      (let [[current steps] (head queue)]
        (when side-effect
          (side-effect {:pt current, :steps steps, :seen seen, :queue queue}))
        (if (or (nil? current)
                (>= (long steps) limit)
                (end? current))
          (let [results {:steps   steps
                         :current current
                         :count   (count seen)
                         :queue   queue
                         ; fns, so these are not built if not needed:
                         :seen    #(set (keys seen))
                         :costs   #(update-vals seen second)
                         :path    #(build-path current seen)}]
            (if (= :all return)
              results
              (let [result (results return)]
                (if (fn? result) (result) result))))
          (let [nbs (vec (nb-fn current))
                len (count nbs)
                steps (long steps)
                [queue' seen']
                (loop [i 0
                       q (pop queue)
                       s seen]
                  (if (= i len)
                    [q s]
                    (let [nb (nth nbs i)]
                      (if (valid? nb)
                        (let [cost (+ steps (if cost-fn (long (cost-fn current nb)) 1))]
                          (if (or allow-revisits?
                                  (< cost (long (seen-cost s nb limit))))
                            (recur (inc i) (push q nb cost) (assoc s nb [current cost]))
                            (recur (inc i) q s)))
                        (recur (inc i) q s)))))]
            (recur queue' seen')))))))



(defn dfs
  "Traverse a graph using the DFS algorithm.

  See [[traverse]] for more details."
  [options]
  (traverse :dfs options))

(defn bfs
  "Traverse a graph using the BFS algorithm.

  See [[traverse]] for more details."
  [options]
  (traverse :bfs options))

(defn a-star
  "Traverse a graph using the A* algorithm.

  See [[traverse]] for more details."
  [options]
  (traverse :a-star options))

(defn dijkstra
  "Traverse a graph using the Dijkstra's algorithm.

  See [[traverse]] for more details."
  [options]
  (traverse :dijk options))



(defn bidi-bfs
  "Find the length of the shortest path between two points with bidirectional BFS.

  For a simple case of a known start and end point and when only the length
  of the path is needed, this is faster than the regular, unidirectional, BFS.
  If you need more flexibility, use [[traverse]]."
  [{:keys [start end walls size size-x size-y
           nb-func nb-num nb-cond]
    :or {nb-num 4 , walls #{}}}]
  (let [inbounds? (cond
                    size #(inside? size %)
                    (and size-x size-y) (fn [[x y]] (inside? size-x size-y x y)))
        nb-fn  (neighbours-fn nb-func nb-num)
        valid? (fn [pt]
                 (and (or (nil? inbounds?) (inbounds? pt))
                      (or (nil? nb-cond) (nb-cond pt))))
        expand! (fn [^ArrayList queue ^ArrayList queue'
                     ^HashSet seen ^HashSet seen*]
                  (let [len (.size queue)]
                    (loop [i 0]
                      (when (< i len)
                        (let [nbs  (vec (nb-fn (.get queue i)))
                              nbs-len (count nbs)
                              hit? (loop [j 0]
                                     (when (< j nbs-len)
                                       (let [nb (nth nbs j)]
                                         (if (and (valid? nb)
                                                  (.add seen nb)) ; returns false for an existing element
                                           (if (.contains seen* nb)
                                             true
                                             (do (.add queue' nb)
                                                 (recur (inc j))))
                                           (recur (inc j))))))]
                          (or hit?
                              (recur (inc i))))))))]
    (loop [queue  (doto (ArrayList.) (.add start))
           seen   (HashSet. ^java.util.Collection (conj walls start))
           depth  0
           queue* (doto (ArrayList.) (.add end))
           seen*  (HashSet. ^java.util.Collection (conj walls end))
           depth* 0]
      (cond
        (or (.isEmpty queue) (.isEmpty queue*)) nil
        (> (.size queue) (.size queue*)) (recur queue* seen* depth*
                                                queue  seen  depth)
        :else (let [queue' (ArrayList.)]
                (if (expand! queue queue' seen seen*)
                  (+ depth depth* 1)
                  (recur queue* seen* depth*
                         queue' seen (inc depth))))))))





;; ## Utilities

(defn transpose
  "Transform a matrix of rows into a matrix of columns."
  [matrix]
  (apply mapv vector matrix))

(defn indexed
  "Create a seq of `[idx el]` pairs from a `coll`.

  If `start` is provided, it is used as the first index, otherwise 0."
  ([coll]
   (map-indexed vector coll))
  ([coll start]
   (map vector (iterate inc start) coll)))

(defn count-if
  "An alternative to `(count (filter ...))`."
  ^long [pred xs]
  (reduce
   (fn [^long acc x]
     (if (pred x) (inc acc) acc))
   0
   xs))

(defmacro do-count
  "Similar to the `count-if` function, but allows for a more
  elaborate predicate, i.e. everything that the `doseq` built-in does."
  {:clj-kondo/lint-as 'clojure.core/doseq}
  [seq-exprs]
  `(let [counter# (volatile! 0)]
     (doseq ~seq-exprs
       (vswap! counter# inc))
     @counter#))

(defn sum-map
  "Map a function over a collection and take the sum of the results."
  [f xs]
  (transduce (map f) + xs))

(defn sum-map-indexed
  "Map a function (which takes two arguments `idx` and `el`)
  over a collection and take the sum of the results."
  [f xs]
  (transduce (map-indexed f) + xs))

(defn sum-pmap
  "Parallel map a function over a collection and take the sum of the results."
  [f xs]
  (reduce + (pmap f xs)))

(defn prod-map
  "Map a function over a collection and take the product of the results."
  [f xs]
  (transduce (map f) * xs))

(defn max-map
  "Map a function over a collection and find the maximum value of the results."
  [f xs]
  (reduce max (map f xs)))

(defn max-pmap
  "Parallel map a function over a collection and find the maximum value of the results."
  [f xs]
  (reduce max (pmap f xs)))

(defn find-first
  "Find the first element of a collection which satisfies the predicate."
  [pred xs]
  (reduce
   (fn [_ x]
     (when (pred x) (reduced x)))
   nil
   xs))

(defn find-first-index
  "Find the index of the first element which satisfies the predicate."
  [pred xs]
  (reduce-kv
   (fn [_ idx x]
     (when (pred x) (reduced idx)))
   nil
   xs))


(defn gcd
  "Greatest common divisor."
  (^long [] 1)
  (^long [x] x)
  (^long [^long a ^long b]
   (if (zero? b) a
       (recur b (rem a b)))))

(defn lcm
  "Least common multiple."
  (^long [] 1)
  (^long [x] x)
  (^long [^long a ^long b]
   (* (quot a (gcd a b))
      b)))


(defn count-digits
  "Number of digits.

  Slightly faster than `((comp count str) n)`."
  ^long [^long n]
  (cond
    (zero? n) 1
    (neg? n) (count-digits (- n))
    :else (-> n
              math/log10
              math/floor
              long
              inc)))

(defn sign
  "Sign of an integer."
  ^long [^long x]
  (Long/signum x))

(defn divisible?
  "Check if `n` is divisible by `d`."
  [^long n ^long d]
  (zero? (rem n d)))


(defn binary-search
  "Find a number between `lo` and `hi` which gives `target` as a result of
  applying `func` to it."
  (^long [hi target func] (binary-search 0 hi target func))
  (^long [^long lo ^long hi ^long target func]
   (loop [lo lo
          hi hi]
     (if (> lo hi)
       hi
       (let [mid (quot (+ lo hi) 2)
             res (func mid)]
         (case (compare res target)
           0  mid
           -1 (recur (inc mid) hi)
           1  (recur lo (dec mid))))))))




;; ## Need for Speed

(defn none?
  "A faster version of `not-any?`."
  [pred xs]
  (reduce
   (fn [_ x]
     (if (pred x)
       (reduced false)
       true))
   true
   xs))

(defn array-none?
  "Much, much faster version of `not-any?` for long arrays."
  [pred ^longs arr]
  (loop [idx (dec (alength arr))]
    (if (neg? idx)
      true
      (if (pred (aget arr idx))
        false
        (recur (dec idx))))))


(defn update-2
  "Usually faster than the `update-in` built-in."
  [m k1 k2 f]
  (let [m2 (m k1)
        v (m2 k2)]
    (assoc m k1 (assoc m2 k2 (f v)))))

(defn assoc-2
  "Usually faster than the `assoc-in` built-in."
  [m k1 k2 v]
  (let [m2 (m k1)]
    (assoc m k1 (assoc m2 k2 v))))

(defn assoc-3
  "Usually faster than the `assoc-in` built-in."
  [m k1 k2 k3 v]
  (let [m2 (m k1)]
    (assoc m k1 (assoc-2 m2 k2 k3 v))))


(defn memo
  "A faster variant of the built-in `memoize` function.
  Not thread-safe."
  [f]
  (let [mem (HashMap.)
        missing (Object.)]
    (fn
      ([a]
       (let [v (.getOrDefault mem a missing)]
         (if (identical? v missing)
           (let [ret (f a)]
             (.put mem a ret) ret)
           v)))
      ([a b]
       (let [k [a b]
             v (.getOrDefault mem k missing)]
         (if (identical? v missing)
           (let [ret (f a b)]
             (.put mem k ret) ret)
           v)))
      ([a b c]
       (let [k [a b c]
             v (.getOrDefault mem k missing)]
         (if (identical? v missing)
           (let [ret (f a b c)]
             (.put mem k ret) ret)
           v)))
      ([a b c & more]
       (let [k (into [a b c] more)
             v (.getOrDefault mem k missing)]
         (if (identical? v missing)
           (let [ret (apply f a b c more)]
             (.put mem k ret) ret)
           v))))))
