(ns sketching.sketches
  "Two theta sketches per attribute, stored on the attribute's own entity:

      :artist/name
        :sketch.entities/k       4096
        :sketch.entities/theta   9223372036854775807
        :sketch.entities/hashes  #{81… 112… …}
        :sketch.values/k         4096
        :sketch.values/theta     7655398790589463920
        :sketch.values/hashes    #{…}

  The entity sketch holds the entity ids of the attribute's datoms and the value sketch
  holds their values. Theta is on the same scale as the hashes, so a query compares them
  directly.

  `:sketch/transact` keeps them current: it is a database function, so the transactor loads
  this namespace and runs `with-sketches` inside each transaction sent through it."
  (:require [datomic.api :as d]
            [sketching.theta :as theta]))

(def ^:private sides
  "The attributes that store each sketch."
  {:entities {:k :sketch.entities/k :theta :sketch.entities/theta :hashes :sketch.entities/hashes}
   :values   {:k :sketch.values/k :theta :sketch.values/theta :hashes :sketch.values/hashes}})

(defn- side-schema [{:keys [k theta hashes]} holds]
  [{:db/ident       k
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         (str "The most hashes the sketch of " holds " keeps.")}
   {:db/ident       theta
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         (str "The hash below which the sketch of " holds " keeps every hash.")}
   {:db/ident       hashes
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/many
    :db/index       true
    :db/doc         (str "The hashes the sketch of " holds " keeps.")}])

(def schema
  (concat (side-schema (:entities sides) "this attribute's entity ids")
          (side-schema (:values sides) "this attribute's values")))

(def transact-function
  {:db/ident :sketch/transact
   :db/doc   "Transacts `tx-data` and folds its assertions into the sketches of the attributes it touches."
   :db/fn    (d/function {:lang     :clojure
                          :requires '[[sketching.sketches]]
                          :params   '[db tx-data]
                          :code     '(sketching.sketches/with-sketches db tx-data)})})

;; ---- which attributes

(defn sketched?
  "Whether the attribute `ident` gets sketches: every attribute outside Datomic's own
  namespaces and the sketches' own."
  [ident]
  (let [ns (namespace ident)]
    (not (or (nil? ns)
             (= "db" ns)
             (.startsWith ^String ns "db.")
             (= "fressian" ns)
             (.startsWith ^String ns "sketch")))))

(defn sketched-attributes
  "The entity ids of every sketched attribute."
  [db]
  (->> (d/q '[:find [?a ...] :where [:db.part/db :db.install/attribute ?a]] db)
       (filter #(sketched? (d/ident db %)))))

;; ---- reading

(defn- stored-sketch
  "`attribute`'s sketch of its :entities or :values, empty until it has one."
  [db attribute side]
  (let [{k-attribute :k theta-attribute :theta hashes-attribute :hashes} (sides side)
        entity (d/entity db attribute)]
    (if-let [k (get entity k-attribute)]
      (theta/stored k (get entity theta-attribute) (map :v (d/datoms db :eavt attribute hashes-attribute)))
      (theta/sketch []))))

(defn sketches
  "The entity and value sketches of `attribute`."
  [db attribute]
  {:entities (stored-sketch db attribute :entities)
   :values   (stored-sketch db attribute :values)})

(defn complete?
  "Whether `db` has attributes to sketch and each has both of its sketches."
  [db]
  (let [stored-ks (map :k (vals sides))
        attributes (sketched-attributes db)]
    (and (seq attributes)
         (every? (fn [attribute]
                   (let [entity (d/entity db attribute)]
                     (every? #(get entity %) stored-ks)))
                 attributes))))

;; ---- writing

(defn- store-tx
  "Transaction data that stores `sketch` as `attribute`'s sketch of its :entities or
  :values. The hashes change by the ones the sketch gains and loses, so a value whose hash
  falls above theta writes nothing."
  [db attribute side sketch]
  (let [{k-attribute :k theta-attribute :theta hashes-attribute :hashes} (sides side)
        wanted (set (:hashes sketch))
        held (set (map :v (d/datoms db :eavt attribute hashes-attribute)))]
    (concat [{:db/id attribute k-attribute (:k sketch) theta-attribute (:theta sketch)}]
            (for [h wanted :when (not (held h))] [:db/add attribute hashes-attribute h])
            (for [h held :when (not (wanted h))] [:db/retract attribute hashes-attribute h]))))

(defn- fold-tx
  "Transaction data that folds `datoms` into `attribute`'s sketches."
  [db attribute datoms]
  (let [{:keys [entities values]} (sketches db attribute)]
    (concat (store-tx db attribute :entities (theta/union entities (theta/sketch (map :e datoms))))
            (store-tx db attribute :values (theta/union values (theta/sketch (map :v datoms)))))))

(defn with-sketches
  "`tx-data` followed by the sketch updates for its assertions.

  `d/with` applies `tx-data` to `db` to learn the entity ids its tempids become. The sketch
  updates only assert and retract on attributes, which already exist, so the transaction
  creates exactly the entities `d/with` did and gives them the same ids."
  [db tx-data]
  (let [report (d/with db tx-data)
        tx (d/t->tx (d/basis-t (:db-after report)))
        assertions (->> (:tx-data report)
                        (filter :added)
                        (remove #(= tx (:e %)))
                        (filter #(sketched? (d/ident db (:a %)))))]
    (into (vec tx-data)
          (mapcat (fn [[attribute datoms]] (fold-tx db attribute datoms)))
          (group-by :a assertions))))

(defn transact
  "Transacts `tx-data` with its sketch updates."
  [conn tx-data]
  (d/transact conn [[:sketch/transact tx-data]]))

;; ---- setting up

(defn rebuild!
  "Sketches every datom of every sketched attribute from the AEVT index."
  [conn]
  (let [db (d/db conn)]
    (doseq [attribute (sketched-attributes db)
            :let [datoms (d/datoms db :aevt attribute)]]
      @(d/transact conn (concat (store-tx db attribute :entities (theta/sketch (map :e datoms)))
                                (store-tx db attribute :values (theta/sketch (map :v datoms))))))))

(defn install!
  "Installs the sketch attributes and :sketch/transact, then sketches the data already there."
  [conn]
  @(d/transact conn schema)
  @(d/transact conn [transact-function])
  (rebuild! conn))
