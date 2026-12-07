;; Command-line / agent access to the same read-only portfolio view as the web page.
;; Reuses src/portfolio/chain.cljs and tree.cljs unchanged (they run under nbb).
;;
;;   npx nbb -cp src bin/portfolio.cljs [options] ADDRESS[~label] ...
;;
;; Options:
;;   --format tree|json|edn   output (default tree: indented text)
;;   --tui                    interactive tree in the terminal (mouse and keyboard)
;;   --no-groups              don't look for group accounts the addresses control
;;   --no-prices              skip USD valuation
;;   --activity               add recent transactions per account (slower)
;;   --accounts PATH|-        read addresses from an EDN file, or stdin with -:
;;                            {:label "pb1..."} or ["pb1..." "pb1...~label"]
;;   --config PATH            endpoints file (default: endpoints.edn next to src/)
;;   --help
;;
;; Read-only: plain HTTP GETs and CosmWasm smart queries. No keys, no signing.
(ns portfolio-cli
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [promesa.core :as p]
            [portfolio.chain :as c]
            [portfolio.activity :as act]
            [portfolio.tree :as t]
            [portfolio.tui :as tui]))

(def config (atom nil))

(def usage
  (str "Usage: npx nbb -cp src bin/portfolio.cljs [--format tree|json|edn | --tui] [--no-groups] [--no-prices] [--activity]\n"
       "                                          [--config endpoints.edn] [--accounts FILE|-] ADDRESS[~label] ...\n"))

;; ============================================================ args & config

(def address-re #"^(pb|tp)1[02-9ac-hj-np-z]{38,58}$")

(defn parse-accounts
  "EDN text -> {:accounts [{:address :label}]} or {:error msg}. Takes a map
   {:label \"pb1...\"} or a vector of \"pb1...\" / \"pb1...~label\".
   Errors never repeat the input: it's the user's private data."
  [txt]
  (let [txt (str/replace txt #"[“”]" "\"") ; macOS text fields may curl quotes
        v   (try (edn/read-string txt) (catch :default _ nil))
        as  (cond
              (map? v)        (for [[k a] v] {:address a :label (if (keyword? k) (name k) (str k))})
              (sequential? v) (for [s v :let [[a l] (str/split (str s) #"~" 2)]] {:address a :label l}))
        bad (keep-indexed (fn [i {:keys [address]}]
                            (when-not (and (string? address) (re-matches address-re address)) (inc i)))
                          as)]
    (cond
      (empty? as) {:error "--accounts: expected EDN like {:main \"pb1...\", :savings \"pb1...\"}"}
      (seq bad)   {:error (str "--accounts: not a Provenance address: entry " (str/join ", " bad))}
      :else       {:accounts (vec as)})))

(defn load-accounts
  "Add the accounts from --accounts (if given) to the options."
  [{:keys [accounts-from] :as o}]
  (if (or (nil? accounts-from) (:error o) (:help? o))
    o
    (let [r (try (parse-accounts (fs/readFileSync (if (= "-" accounts-from) 0 accounts-from) "utf8"))
                 (catch :default _ {:error (str "--accounts: cannot read " (if (= "-" accounts-from) "stdin" accounts-from))}))]
      (if (:error r) (merge o r) (update o :accounts into (:accounts r))))))

(defn unique-accounts
  "Each address once (first label wins), so nothing is counted twice."
  [accounts]
  (:out (reduce (fn [{:keys [seen] :as m} {:keys [address] :as a}]
                  (if (seen address) m (-> m (update :seen conj address) (update :out conj a))))
                {:seen #{} :out []} accounts)))

(defn parse-args [args]
  (loop [[a & more :as as] args
         o {:format "tree" :groups? true :prices? true :accounts []}]
    (cond
      (empty? as) o
      (= a "--help") (assoc o :help? true)
      (= a "--format") (recur (rest more) (assoc o :format (first more)))
      (= a "--config") (recur (rest more) (assoc o :config (first more)))
      (= a "--accounts") (if (seq more)
                           (recur (rest more) (assoc o :accounts-from (first more)))
                           (assoc o :error "--accounts needs a file, or - for stdin"))
      (= a "--tui") (recur more (assoc o :tui? true))
      (= a "--no-groups") (recur more (assoc o :groups? false))
      (= a "--no-prices") (recur more (assoc o :prices? false))
      (= a "--activity") (recur more (assoc o :activity? true))
      (str/starts-with? a "--") (assoc o :error (str "Unknown option " a))
      :else (let [[addr lbl] (str/split a #"~" 2)]
              (if (re-matches address-re addr)
                (recur more (update o :accounts conj {:address addr :label lbl}))
                (assoc o :error (str "Not a Provenance address: " addr)))))))

(def script-file *file*)

(defn default-config-path []
  ;; bin/portfolio.cljs -> repo root
  (path/join (path/dirname (path/dirname (path/resolve script-file))) "endpoints.edn"))

(defn load-config [p]
  (edn/read-string (fs/readFileSync p "utf8")))

;; ============================================================ helpers

(defn last4 [a] (str "…" (subs a (- (count a) 4))))

(defn usd-str [v18]
  (let [s (c/big->dec v18 18 2)
        [i f] (str/split s #"\." 2)]
    (if (and (= "0" s) (c/big-pos? v18))
      "<$0.01"
      (str "$" (c/group3 (str i "." (subs (str f "00") 0 2)))))))

(defn unpriced-symbols [infos prices holdings]
  (set (for [[d v] holdings
             :when (and (not (str/starts-with? d "nft/")) (c/big-pos? v)
                        (nil? (c/usd-value infos prices d v)))]
         (or (:symbol (get infos d)) d))))

;; ============================================================ load

(defn activity-ctx [cfg]
  (let [eps (:endpoints cfg)
        sel (keep (fn [i] (some #(when (= i (:id %)) %) eps)) (get-in cfg [:activity :endpoints]))]
    {:endpoints (vec (if (seq sel) sel (filter :enabled? eps)))}))

(defn load-activity [cfg ctx res]
  (let [actx (activity-ctx cfg)]
    (p/let [since (act/history-start actx)
            rs    (p/all (for [{:keys [address]} (:reports res)]
                           (p/catch (p/let [r (act/account-activity actx address (:pools res)
                                                                    {:limit (or (get-in cfg [:activity :limit]) 20)})]
                                      [address (assoc r :status :ok :since since)])
                                    (fn [e] [address {:status :error :error (ex-message e)}]))))
            acts  (into {} rs)
            miss  (remove #(contains? (:denoms res) %) (mapcat :denoms (vals acts)))
            ds    (when (seq miss) (c/resolve-denoms ctx (zipmap miss (repeat 1))))]
      {:activity acts :denoms ds})))

(defn load-all [cfg {:keys [accounts groups? prices? activity?]}]
  (let [ctx {:endpoints (filterv :enabled? (:endpoints cfg))
             :prime-code-ids (:prime-code-ids cfg)}]
    (p/let [res    (c/portfolio ctx (mapv :address accounts) {:include-groups? groups?})
            pr     (when prices?
                     (p/catch (c/fetch-prices (:prices cfg)) (fn [e] {:error (ex-message e)})))
            miss   (when (:prices pr)
                     (unpriced-symbols (:denoms res) (:prices pr) (get-in res [:totals :holdings])))
            est    (if (and (seq miss) (:estimate-prices cfg))
                     (p/catch (c/fetch-estimates (:estimate-prices cfg) miss) (fn [_] {}))
                     {})
            acts   (when activity? (load-activity cfg ctx res))]
      {:ctx ctx
       :result (cond-> res (:denoms acts) (update :denoms merge (:denoms acts)))
       :activity (:activity acts)
       :prices (cond-> pr (:prices pr) (update :prices merge est))})))

;; ============================================================ output

(defn amount-map [infos [d v]]
  (let [{:keys [symbol exponent]} (get infos d)]
    {:denom d
     :symbol (or symbol d)
     :amount (if exponent (c/big->dec v exponent) (str v))
     :base-units (str v)}))

(defn node->data
  "Tree node as plain data: BigInts become decimal strings, report details are
   attached to accounts (kind, grants, group) for agents that need them."
  [infos prices reps node]
  (let [[d _ :as a] (:amount node)
        sym (when d (:symbol (get infos d)))
        px  (when sym (get prices sym))
        rep (when (str/starts-with? (str (:id node)) "acct/") (get reps (:address node)))]
    (cond-> {:label (:label node)}
      a                    (assoc :amount (amount-map infos a))
      (:amount-text node)  (assoc :amount {:symbol (:amount-sym node) :amount (:amount-text node)})
      (:usd node)          (assoc :usd (c/big->dec (:usd node) 18 2))
      (and a (nil? (:usd node)) (not (:overlay? node))) (assoc :usd nil :unpriced true)
      (:estimated? px)     (assoc :price-estimated-from (:source px))
      (:assumed? px)       (assoc :price-assumed true)
      (:rate node)         (assoc :usd-per-unit (:rate node))
      (:note node)         (assoc :note (:note node))
      (:overlay? node)     (assoc :overlay true)
      (:warn? node)        (assoc :warning true)
      (:address node)      (assoc :address (:address node))
      (and rep (= (:id node) (str "acct/" (:address node))))
      (assoc :kind (some-> (:kind rep) name)
             :controlled-by (:controlled-by node)
             :errors (not-empty (:errors rep)))
      (:event node)
      (assoc :event (let [e (:event node)
                          am (fn [m] (mapv #(amount-map infos %) m))]
                      (cond-> (select-keys e [:kind :time :height :hash :pool :pool-address :with :from :to
                                              :group-account :inner :types])
                        true (update :kind name)
                        (:coins e) (assoc :coins (am (:coins e)))
                        (:in e) (assoc :in (am (:in e)))
                        (:out e) (assoc :out (am (:out e))))))
      (= :access (:content node))
      (assoc :grants (mapv (fn [g] {:grantee (:grantee g) :type (:type g) :msg (str (:msg g))
                                    :expiration (:expiration g)})
                           (:grants (get reps (:address node))))
             :group (:group (get reps (:address node))))
      (seq (:children node))
      (assoc :children (mapv #(node->data infos prices reps %) (:children node))))))

(defn node-texts
  "[amount usd] of a tree node as text, nil when it has none."
  [infos prices node]
  (let [[d v] (:amount node)
        sym (when d (:symbol (get infos d)))
        amt (cond d (let [f (c/fmt-amount infos d v 2)] (str (:amount f) " " (:symbol f)))
                  (:amount-text node) (str (:amount-text node) " " (:amount-sym node)))
        usd (cond (:usd-text node) (:usd-text node)
                  (:usd node) (str (usd-str (:usd node))
                                   (when (get-in prices [sym :estimated?]) " est.")
                                   (when (get-in prices [sym :assumed?]) " assumed"))
                  (and d (not (:overlay? node))) "no market")]
    [amt usd]))

(defn tree-text [infos prices node depth]
  (let [[amt usd] (node-texts infos prices node)
        line (str (apply str (repeat depth "  "))
                  (when (:warn? node) "! ")
                  (:label node)
                  (when amt (str "  " amt))
                  (when usd (str "  " usd))
                  (when (:note node) (str "  — " (:note node))))]
    (cons line (mapcat #(tree-text infos prices % (inc depth)) (:children node)))))

(defn access-rows
  "Who else can act on an account, as rows for the interactive tree."
  [infos name-fn id {:keys [grants group]}]
  (vec (concat
        (when group
          (cons {:id (str id "/group") :label (str "group " (:group-id group) ", threshold " (:threshold group))}
                (for [{:keys [address weight]} (:members group)]
                  {:id (str id "/member/" address) :label (str "member " (name-fn address) " (weight " weight ")")})))
        (map-indexed
         (fn [i g]
           {:id (str id "/grant/" i)
            :label (str (name-fn (:grantee g)) " may " (last (str/split (str (:msg g)) #"\.")))
            :amt (when (seq (:limit g)) (str "limit " (act/coins-str infos (:limit g))))
            :warn? (nil? (:expiration g))
            :note (if-let [e (:expiration g)] (str "until " (subs e 0 10)) "never expires")})
         grants))))

(defn tui-row
  "Tree node -> row for portfolio.tui."
  [{:keys [infos px reps name-fn] :as m} node]
  (let [[amt usd] (node-texts infos px node)
        rep (get reps (:address node))
        errs (when (= (:id node) (str "acct/" (:address node))) (keys (:errors rep)))]
    (merge (select-keys node [:id :label :note :overlay?])
           {:amt amt :usd usd :warn? (boolean (or (:warn? node) (seq errs)))
            :children (if (= :access (:content node))
                        (access-rows infos name-fn (:id node) rep)
                        (mapv #(tui-row m %) (:children node)))}
           (when (seq errs) {:note (str "partial data: could not load " (str/join ", " (sort (map name errs))))}))))

(defn estimated-text [meta]
  (when-let [e (not-empty (get-in meta [:prices :estimated]))]
    (str "Estimated prices (no Figure market): "
         (str/join ", " (for [[s v] (sort e)] (str s " $" v))))))

(defn head-text [head]
  (str "Block " (:height head) " · " (:time head) " · " (:chain-id head) " · data unverified (REST)"))

(defn prepare
  "Loaded data -> what every output format needs."
  [{:keys [result prices activity]} names]
  (let [infos (:denoms result)
        px    (:prices prices)
        name-fn (fn [a] (if-let [l (get names a)] (str l " " (last4 a)) (last4 a)))
        tree  (t/portfolio-tree {:infos infos :prices px
                                 :classes (:asset-classes @config)
                                 :pools (:pools result)
                                 :activity activity
                                 :name-fn name-fn}
                                result)
        reps  (into {} (map (juxt :address identity) (:reports result)))
        head  (:head result)
        alarms (filter :alarm? (:pegs prices))
        meta  {:chain-id (:chain-id head) :height (:height head) :time (:time head)
               :data "unverified (REST)"
               :prices (cond (:error prices) {:error (:error prices)}
                             px {:source "Figure Markets last trades" :fetched-at (:fetched-at prices)
                                 :estimated (into {} (for [[s v] px :when (:estimated? v)] [s (:usd v)]))
                                 :assumed (vec (sort (for [[s v] px :when (:assumed? v)] s)))}
                             :else nil)
               :hidden-empty-group-accounts (:hidden-empty result)
               :incomplete (boolean (seq (:warnings result)))
               :warnings (vec (concat (:warnings result)
                                      (for [{:keys [symbol market fixed]} alarms]
                                        (str symbol " trades at $" market ", away from its $" fixed " value"))))}]
    {:infos infos :px px :tree tree :reps reps :head head :meta meta :name-fn name-fn
     :price-error (:error prices)}))

(defn tui-view [data names]
  (let [{:keys [tree head meta price-error] :as m} (prepare data names)]
    {:title (head-text head)
     :incomplete? (:incomplete meta)
     :warnings (cond->> (:warnings meta) price-error (cons (str "Prices unavailable: " price-error)))
     :notes (remove nil? [(estimated-text meta)])
     :tree (tui-row m tree)}))

(defn report [data names fmt]
  (let [{:keys [infos px tree reps head meta price-error]} (prepare data names)]
    (case fmt
      "json" (js/JSON.stringify (clj->js (assoc meta :tree (node->data infos px reps tree))) nil 2)
      "edn"  (pr-str (assoc meta :tree (node->data infos px reps tree)))
      (str/join "\n"
                (concat [(head-text head)]
                        (when (:incomplete meta) ["! INCOMPLETE: some data could not be loaded, totals may be too low (see warnings below)"])
                        (tree-text infos px tree 0)
                        (when-let [s (estimated-text meta)] [s])
                        (when price-error [(str "Prices unavailable: " price-error)])
                        (map #(str "! " %) (:warnings meta)))))))

;; ============================================================ main

(defn main [args]
  (let [o (-> (parse-args args) load-accounts (update :accounts unique-accounts))]
    (cond
      (:help? o) (do (print usage) (js/process.exit 0))
      (:error o) (do (binding [*print-fn* *print-err-fn*] (println (:error o)) (print usage)) (js/process.exit 2))
      (empty? (:accounts o)) (do (binding [*print-fn* *print-err-fn*] (print usage)) (js/process.exit 2))
      (not (#{"tree" "json" "edn"} (:format o)))
      (do (binding [*print-fn* *print-err-fn*] (println "Unknown format" (:format o))) (js/process.exit 2))
      :else
      (let [cfg   (load-config (or (:config o) (default-config-path)))
            names (into {} (keep (fn [{:keys [address label]}] (when label [address label]))) (:accounts o))]
        (reset! config cfg)
        (if (:tui? o)
          (tui/run (fn [refresh?]
                     (when refresh? (c/reset-caches!))
                     (p/let [data (load-all cfg o)] (tui-view data names))))
          (-> (load-all cfg o)
              (p/then (fn [data] (println (report data names (:format o)))))
              (p/catch (fn [e]
                         (binding [*print-fn* *print-err-fn*] (println "Failed:" (ex-message e)))
                         (js/process.exit 1)))))))))

(main (vec *command-line-args*))
