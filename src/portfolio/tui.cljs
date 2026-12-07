(ns portfolio.tui
  "Interactive tree in the terminal (nbb only, not loaded by the web page).
   Knows nothing about portfolios: `run` gets a function that loads a view.

   View: {:title text :incomplete? bool :warnings [text] :notes [text] :tree row}
   Row:  {:id :label :amt :usd :note :warn? :overlay? :children [row]}"
  (:require ["fs" :as fs]
            ["tty" :as tty]
            [clojure.string :as str]
            [promesa.core :as p]))

(def ^:private ESC "\u001b")
(defn- sgr [codes s] (str ESC "[" codes "m" s ESC "[0m"))

(defn clean
  "Safe to print: text from the chain must not carry terminal control codes.
   Astral characters (emoji) become ? because their width is uncertain."
  [s]
  (-> (str s)
      (str/replace (js/RegExp. "[\\u0000-\\u001f\\u007f-\\u009f\\u200b-\\u200f\\u2028-\\u202e\\u2060-\\u2069\\ufeff]" "g") "")
      (str/replace (js/RegExp. "[\\ud800-\\udbff][\\udc00-\\udfff]" "g") "?")))

(defn fit [s w] (cond (<= w 0) ""
                      (<= (count s) w) s
                      :else (str (subs s 0 (dec w)) "…")))
(defn pad [s w] (let [s (fit s w)] (str s (apply str (repeat (- w (count s)) " ")))))
(defn lpad [s w] (let [s (fit s w)] (str (apply str (repeat (- w (count s)) " ")) s)))

(defn wrap
  "Break text into lines of at most w characters."
  [s w]
  (loop [words (str/split s #" +") line "" out []]
    (if-let [x (first words)]
      (cond (= "" line) (recur (rest words) (fit x w) out)
            (<= (+ (count line) 1 (count x)) w) (recur (rest words) (str line " " x) out)
            :else (recur words "" (conj out line)))
      (if (= "" line) out (conj out line)))))

;; ============================================================ rows

(defn visible
  "The rows on show, top to bottom, with :depth and :parent (id)."
  [open row depth parent]
  (cons (assoc row :depth depth :parent parent)
        (when (open (:id row))
          (mapcat #(visible open % (inc depth) (:id row)) (:children row)))))

(defn branch-ids [row]
  (when (seq (:children row)) (cons (:id row) (mapcat branch-ids (:children row)))))

(defn row-parts
  "A row's text fitted to the pane. :cut? when some of it doesn't fit."
  [cols open {:keys [id label note depth children]}]
  (let [amt?  (>= cols 70)
        aw    (if amt? 26 0)
        uw    (if (>= cols 40) 18 14)
        lw    (max 1 (- cols aw uw 1))
        caret (cond (empty? children) "  " (open id) "▾ " :else "▸ ")
        full  (str (apply str (repeat (* 2 depth) " ")) caret (clean label))
        left  (fit full lw)
        room  (- lw (count left) 2)
        note  (clean note)
        nt    (if (and (seq note) (> room 6)) (str "  " (fit note room)) "")]
    {:amt? amt? :aw aw :uw uw :lw lw :left left :nt nt
     :cut? (or (not= full left) (and (seq note) (not= nt (str "  " note))))}))

(defn row-line [cols open selected? {:keys [amt usd depth warn? overlay?] :as row}]
  (let [{:keys [amt? aw uw lw left nt]} (row-parts cols open row)
        gap   (apply str (repeat (- lw (count left) (count nt)) " "))
        right (str (when amt? (lpad (clean amt) aw)) (lpad (clean usd) uw))]
    (if selected?
      (sgr "7" (str left nt gap right " "))
      (str (sgr (cond warn? "33" overlay? "3" (zero? depth) "1" :else "0") left)
           (sgr "2" nt) gap
           (if overlay? (sgr "2" right) right)))))

;; ============================================================ state

(defonce ^:private state
  (atom {:view nil :open #{} :sel nil :top 0 :loading-since nil :error nil}))

(defn- size [] [(or (.-columns js/process.stdout) 80) (or (.-rows js/process.stdout) 24)])

(defn layout
  "Everything needed to draw, or to find the row under a click."
  [{:keys [view open sel top loading-since error]} [cols rows]]
  (let [secs   (when loading-since (js/Math.floor (/ (- (js/Date.now) loading-since) 1000)))
        vis    (when view (vec (visible open (:tree view) 0 nil)))
        idx    (or (first (keep-indexed (fn [i r] (when (= sel (:id r)) i)) vis)) 0)
        cur    (get vis idx)
        lines  (fn [style texts] (for [t texts l (wrap (clean t) (dec cols))] (sgr style l)))
        header (concat
                (lines "2" [(str (or (:title view) "Provenance portfolio")
                                 (when secs (str " · " (if view "refreshing" "loading") "… " secs " s")))])
                (when error (take 3 (lines "31" [(str "Failed: " error)])))
                (when (:incomplete? view)
                  (lines "31" ["! INCOMPLETE: some data could not be loaded, totals may be too low. Press r to retry."]))
                (take 4 (lines "31" (map #(str "! " %) (:warnings view)))))
        footer (concat
                (take 3 (lines "0" (remove str/blank? [(:note cur)])))
                (when (= idx 0) (take 2 (lines "2" (:notes view))))
                [(sgr "2" (fit "click or ↑↓ ←→ · e expand all · c collapse · r refresh · q quit" (dec cols)))])
        header (vec (take (max 1 (- rows 4)) header))
        body   (max 1 (- rows (count header) (count footer)))
        top    (-> (or top 0) (min (max 0 (- (count vis) body))) (max 0))]
    {:header header :footer footer :body body :top top :vis vis :idx idx :cur cur}))

(defn- keep-selected-in-view [st]
  (let [{:keys [idx body top]} (layout st (size))]
    (assoc st :top (cond (< idx top) idx
                         (>= idx (+ top body)) (inc (- idx body))
                         :else top))))

(defn row-at
  "The row on screen line y (from 1), or nil."
  [st y]
  (let [{:keys [header top vis body]} (layout st (size))
        i (- y 1 (count header))]
    (when (< -1 i body) (get vis (+ top i)))))

(defn popup
  "Box with the full text of the row under the mouse, just below that row (above
   it when there's no room), or nil. Uses absolute cursor positions."
  [{:keys [hover] :as st} [cols rows]]
  (let [{:keys [id y]} hover
        row (when hover (row-at st y))]
    (when (and row (= id (:id row)) (>= cols 24))
      (let [x     (min (+ 3 (* 2 (:depth row))) (- cols 20)) ; keeps at least 16 columns of text
            w     (min 72 (- cols x 4))
            text  (take (max 1 (- rows 4))
                        (mapcat #(wrap (clean %) w) (remove str/blank? [(:label row) (:note row)])))
            w     (apply max (map count text))
            bar   (apply str (repeat (+ w 2) "─"))
            box   (concat [(str "┌" bar "┐")] (for [t text] (str "│ " (pad t w) " │")) [(str "└" bar "┘")])
            h     (count box)
            y0    (cond (<= (+ y h) rows) (inc y)
                        (pos? (- y h)) (- y h)
                        :else (max 1 (inc (- rows h))))]
        (apply str (map-indexed (fn [i l] (str ESC "[" (+ y0 i) ";" x "H" (sgr "0;36" l))) box))))))

(defn- draw! []
  (let [[cols _ :as sz] (size)
        st @state
        {:keys [header footer body top vis idx]} (layout st sz)
        rows (map-indexed (fn [i r] (row-line cols (:open st) (= idx (+ top i)) r))
                          (take body (drop top vis)))
        fill (repeat (- body (count rows)) "")]
    (.write js/process.stdout
            (str ESC "[?2026h" ESC "[H" ; synchronized update: no flicker where supported
                 (str/join "\r\n" (map #(str ESC "[0m" ESC "[2K" %) (concat header rows fill footer)))
                 ESC "[J" (popup st sz) ESC "[?2026l"))))

;; ============================================================ actions

(defn- toggle [st id] (update st :open #(if (% id) (disj % id) (conj % id))))

(defn act
  "New state after an action."
  [st action]
  (let [{:keys [vis idx cur body top]} (layout st (size))
        go (fn [i] (keep-selected-in-view
                    (assoc st :sel (:id (get vis (max 0 (min (dec (count vis)) i)))) :top top)))
        kids? (seq (:children cur))
        open? (contains? (:open st) (:id cur))]
    (if (empty? vis)
      st
      (case action
        :up (go (dec idx))            :down (go (inc idx))
        :page-up (go (- idx body))    :page-down (go (+ idx body))
        :home (go 0)                  :end (go (dec (count vis)))
        :wheel-up   (assoc st :top (max 0 (- top 3)))
        :wheel-down (assoc st :top (max 0 (min (+ top 3) (- (count vis) body))))
        :toggle (if kids? (keep-selected-in-view (toggle st (:id cur))) st)
        :right (cond (and kids? (not open?)) (keep-selected-in-view (toggle st (:id cur)))
                     kids? (go (inc idx))
                     :else st)
        :left (cond (and kids? open?) (toggle st (:id cur))
                    (:parent cur) (go (first (keep-indexed (fn [i r] (when (= (:parent cur) (:id r)) i)) vis)))
                    :else st)
        :expand (keep-selected-in-view (assoc st :open (set (branch-ids (:tree (:view st))))))
        :collapse (assoc st :open #{(:id (:tree (:view st)))} :sel (:id (:tree (:view st))) :top 0)
        st))))

(defn hover
  "Mouse at x, y: remember the row there if its text is cut off. Returns st itself
   when nothing changes, so most mouse movement needs no redraw."
  [st x y]
  (let [[cols _] (size)
        row (row-at st y)
        {:keys [cut? lw]} (when row (row-parts cols (:open st) row))
        h   (when (and cut? (<= x lw)) {:id (:id row) :y y})]
    (if (= h (:hover st)) st (assoc st :hover h))))

(defn click [st y]
  (let [{:keys [top]} (layout st (size))
        row (row-at st y)]
    (cond-> (dissoc st :hover)
      row (assoc :sel (:id row) :top top)
      (seq (:children row)) (toggle (:id row)))))

(def ^:private keymap
  {"[A" :up "OA" :up "[B" :down "OB" :down "[C" :right "OC" :right "[D" :left "OD" :left
   "[5~" :page-up "[6~" :page-down "[H" :home "[F" :end "OH" :home "OF" :end "[1~" :home "[4~" :end
   "k" :up "j" :down "l" :right "h" :left "g" :home "G" :end
   " " :toggle "\r" :toggle "e" :expand "c" :collapse "r" :refresh "q" :quit "\u0003" :quit})

(def ^:private token-re
  (js/RegExp. (str ESC "\\[<\\d+;\\d+;\\d+[Mm]|" ESC "\\[[0-9;]*[A-Za-z~]|" ESC "O[A-Za-z]|[^]") "g"))

(defn parse-input
  "Terminal input -> actions: keywords, [:click y] or [:hover x y]."
  [s]
  (keep (fn [t]
          (if-let [[_ b x y k] (re-matches (js/RegExp. (str ESC "\\[<(\\d+);(\\d+);(\\d+)([Mm])")) t)]
            (when (= "M" k)
              (case b "0" [:click (js/parseInt y)] "64" :wheel-up "65" :wheel-down
                "35" [:hover (js/parseInt x) (js/parseInt y)] nil))
            (keymap (if (str/starts-with? t ESC) (subs t 1) t))))
        (or (.match s token-re) [])))

;; ============================================================ terminal

(defn run
  "Show the tree until the user quits. load-view: (fn [refresh?]) -> promise of a view."
  [load-view]
  (let [;; stdin may be a pipe (--accounts -), so read keys from the terminal itself
        input   (try (tty/ReadStream. (fs/openSync "/dev/tty" "r")) (catch :default _ nil))
        timer   (atom nil)
        pending (atom "")
        unhover (atom nil)
        restore (fn []
                  (try (.setRawMode input false) (catch :default _ nil))
                  (try (fs/writeSync 1 (str ESC "[?1006l" ESC "[?1003l" ESC "[?1000l" ESC "[?7h" ESC "[?25h" ESC "[0m" ESC "[?1049l"))
                       (catch :default _ nil)))
        load!   (fn [refresh?]
                  (when-not (:loading-since @state)
                    (swap! state assoc :loading-since (js/Date.now) :error nil)
                    (reset! timer (js/setInterval draw! 500))
                    (let [done (fn [f] (js/clearInterval @timer) (swap! state f) (draw!))]
                      (-> (p/resolved nil)
                          (p/then (fn [_] (load-view refresh?)))
                          (p/then (fn [v]
                                    (done (fn [st]
                                            (let [root (:id (:tree v))]
                                              (cond-> (assoc st :view v :loading-since nil)
                                                (nil? (:view st)) (assoc :open #{root} :sel root)))))))
                          (p/catch (fn [e] (done #(assoc % :loading-since nil :error (or (ex-message e) (str e))))))))
                    (draw!)))
        on-data (fn [d]
                  (let [s   (str @pending d)
                        ;; an escape sequence may arrive in pieces
                        cut (.search s (js/RegExp. (str ESC "(\\[<?[0-9;]*|O)?$")))
                        now (if (neg? cut) s (subs s 0 cut))
                        before @state]
                    (reset! pending (if (neg? cut) "" (subs s cut)))
                    (doseq [a (parse-input now)]
                      (cond (= :quit a) (js/process.exit 0)
                            (= :refresh a) (load! true)
                            (and (vector? a) (= :hover (first a)))
                            (do (swap! state hover (nth a 1) (nth a 2))
                                ;; terminals don't say when the mouse leaves the pane
                                (js/clearTimeout @unhover)
                                (when (:hover @state)
                                  (reset! unhover (js/setTimeout #(do (swap! state dissoc :hover) (draw!)) 8000))))
                            (vector? a) (swap! state click (second a))
                            :else (swap! state #(act (dissoc % :hover) a))))
                    (when-not (identical? before @state) (draw!))))]
    (if-not (and input (.-isTTY js/process.stdout))
      (do (binding [*print-fn* *print-err-fn*] (println "--tui needs an interactive terminal"))
          (js/process.exit 2))
      (do
        (.on js/process "exit" restore)
        (doseq [sig ["SIGTERM" "SIGHUP" "SIGINT"]] (.on js/process sig #(js/process.exit 1)))
        (.setRawMode input true)
        (.setEncoding input "utf8")
        (.on input "data" on-data)
        (.on input "error" #(js/process.exit 1))
        (.on input "end" #(js/process.exit 0))
        (.on js/process.stdout "resize" draw!)
        (.write js/process.stdout (str ESC "[?1049h" ESC "[?25l" ESC "[?7l" ESC "[?1000h" ESC "[?1003h" ESC "[?1006h" ESC "[2J"))
        (load! false)))))
