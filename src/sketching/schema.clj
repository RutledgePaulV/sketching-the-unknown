(ns sketching.schema
  "The structure of a database, read from its sketches alone.

  Entity types. Attributes whose entity sketches contain one another describe the same kind
  of entity: every artist with an :artist/name also has an :artist/gid.

  References. An attribute whose value sketch falls inside a type's entity sketch points at
  that type: the values of :release/artists are artists.

  Documents. A JSON document loads as an entity holding its nested objects through component
  attributes. A type whose entities fall inside a component attribute's values is a part of
  the type holding that attribute, and every part belongs to the document at the top.

  Shared values. Attributes whose value sketches overlap can be joined, whether or not the
  schema says so: :release/artistCredit holds the same strings as :artist/name."
  (:require [clojure.string :as str]
            [datomic.api :as d]
            [sketching.sketches :as sketches]
            [sketching.theta :as theta]))

(def same-type-overlap
  "The share of one attribute's entities that must carry another for the two to describe one
  type."
  0.95)

(def reference-overlap
  "The share of an attribute's values that must be entities of a type for the attribute to
  reference that type."
  0.5)

(def part-overlap
  "The share of a type's entities that must be values of a component attribute for the type
  to be a part of the type holding it."
  0.95)

(def shared-value-overlap
  "The share of the smaller value set two attributes must have in common to share values."
  0.05)

(def shared-value-minimum
  "The fewest values two attributes must have in common to share values."
  10)

;; ---- attributes

(defn attributes
  "Every sketched attribute with its declared schema and its sketches."
  [db]
  (for [id (sketches/sketched-attributes db)
        :let [attribute (d/entity db id)
              {:keys [entities values]} (sketches/sketches db id)]]
    {:id          id
     :ident       (:db/ident attribute)
     :value-type  (:db/valueType attribute)
     :cardinality (:db/cardinality attribute)
     :unique      (:db/unique attribute)
     :component   (boolean (:db/isComponent attribute))
     :indexed     (boolean (or (:db/index attribute) (:db/unique attribute)))
     :entities    entities
     :values      values}))

(defn per-value
  "About how many entities hold each value of `attribute`: its entity estimate over its value
  estimate. Identifiers hold about one; a country or a day of the month holds hundreds."
  ^double [attribute]
  (let [values (theta/estimate (:values attribute))]
    (if (zero? values)
      0.0
      (/ (theta/estimate (:entities attribute)) values))))

;; ---- entity types

(defn- groups
  "`items` in groups, with any two items that `same?` accepts in the same group."
  [items same?]
  (let [parent (atom (zipmap items items))
        root (fn root [x] (let [p (@parent x)] (if (= p x) x (root p))))]
    (doseq [a items
            b items
            :when (and (not= a b) (same? a b))]
      (let [ra (root a) rb (root b)]
        (when (not= ra rb)
          (swap! parent assoc ra rb))))
    (vals (group-by root items))))

(defn- same-type? [a b]
  (let [[smaller larger] (sort-by #(theta/estimate (:entities %)) [a b])]
    (<= same-type-overlap (theta/overlap (:entities smaller) (:entities larger)))))

(defn- type-name
  "The namespace most of a type's attributes share."
  [attributes]
  (->> attributes
       (map (comp namespace :ident))
       frequencies
       (apply max-key val)
       key))

(defn- naming-attribute
  "The string attribute that names a type's entities: the type's own name (role-name for
  aws.iam.role), its own id (instance-id for aws.ec2.instance), one called name, or one
  ending in -name."
  [type-name attributes]
  (let [strings (filter #(= :db.type/string (:value-type %)) attributes)
        noun (last (str/split type-name #"\."))
        named (fn [pred] (first (filter #(pred (name (:ident %))) strings)))]
    (or (named #{(str noun "-name")})
        (named #{(str noun "-id")})
        (named #{"name"})
        (named #(str/ends-with? % "-name")))))

(defn- label-attribute
  "The attribute that labels a type's entities: its naming attribute, or else its string
  attribute with the most distinct values."
  [type-name attributes]
  (or (naming-attribute type-name attributes)
      (->> attributes
           (filter #(= :db.type/string (:value-type %)))
           (sort-by #(- (theta/estimate (:values %))))
           first)))

(defn- distinct-names
  "`types` with any shared name told apart by the type's label: one namespace can hold
  entities of two shapes."
  [types]
  (let [counts (frequencies (map :name types))]
    (for [t types]
      (cond-> t
        (< 1 (counts (:name t))) (update :name str " (" (some-> (:label t) name) ")")))))

(defn entity-types
  "The attributes with datoms, grouped into types."
  [attributes]
  (->> (groups (filter #(pos? (theta/estimate (:entities %))) attributes) same-type?)
       (map (fn [group]
              (let [type-name (type-name group)]
                {:name       type-name
                 :attributes (sort-by (comp str :ident) group)
                 :label      (:ident (label-attribute type-name group))
                 :named?     (some? (naming-attribute type-name group))
                 :entities   (reduce theta/union (map :entities group))})))
       distinct-names
       (sort-by :name)))

;; ---- connections

(defn references
  "Each ref or long attribute with the types its values are entities of."
  [attributes types]
  (for [attribute attributes
        :when (#{:db.type/ref :db.type/long} (:value-type attribute))
        type types
        :let [share (theta/overlap (:values attribute) (:entities type))]
        :when (<= reference-overlap share)]
    {:attribute (:ident attribute) :type (:name type) :share share}))

(defn- holder
  "The type holding `type` through one of the `components` attributes."
  [type components type-of]
  (some #(when (<= part-overlap (theta/overlap (:entities type) (:values %)))
           (type-of (:ident %)))
        components))

(defn documents
  "Each type's name with the name of the document it belongs to: the type holding it through
  a component attribute, followed to the top. A top-level type is its own document."
  [attributes types type-of]
  (let [components (filter :component attributes)
        holders (into {} (for [t types] [(:name t) (holder t components type-of)]))
        document (fn document [name seen]
                   (let [up (holders name)]
                     (if (or (nil? up) (seen up)) name (document up (conj seen up)))))]
    (into {} (for [t types] [(:name t) (document (:name t) #{(:name t)})]))))

(defn shared-values
  "Pairs of attributes whose values overlap. Values of different types hash apart, so only
  attributes holding one kind of value pair up; entity ids, refs and longs count as one kind.

  :share is the common values over the smaller value set, and :jaccard the common values
  over the values in either."
  [attributes]
  (let [attributes (vec attributes)]
    (for [[i a] (map-indexed vector attributes)
          b (subvec attributes (inc i))
          :let [common (theta/estimate (theta/intersection (:values a) (:values b)))
                smaller (min (theta/estimate (:values a)) (theta/estimate (:values b)))]
          :when (and (<= shared-value-minimum common)
                     (<= shared-value-overlap (/ common smaller)))]
      {:attributes [(:ident a) (:ident b)]
       :common     common
       :share      (min 1.0 (/ common smaller))
       :jaccard    (min 1.0 (/ common (theta/estimate (theta/union (:values a) (:values b)))))})))

(defn describe
  "The implicit schema of `db`."
  [db]
  (let [attributes (attributes db)
        types (entity-types attributes)
        type-of (into {} (for [t types a (:attributes t)] [(:ident a) (:name t)]))]
    {:basis-t       (d/basis-t db)
     :attributes    (into {} (map (juxt :ident identity)) attributes)
     :types         types
     :type-of       type-of
     :documents     (documents attributes types type-of)
     :references    (references attributes types)
     :shared-values (shared-values attributes)}))

;; ---- as JSON

(defn- summary [s]
  (let [[lower upper] (theta/bounds s)]
    {:estimate (theta/estimate s)
     :lower    lower
     :upper    upper
     :theta    (theta/theta s)
     :retained (theta/retained s)}))

(defn json-view
  "`schema` with every sketch replaced by its estimate."
  [{:keys [attributes types type-of documents] :as schema}]
  {:basis-t       (:basis-t schema)
   :types         (for [t types]
                    {:name       (:name t)
                     :document   (documents (:name t))
                     :label      (:label t)
                     :entities   (summary (:entities t))
                     :attributes (map :ident (:attributes t))})
   :attributes    (for [a (sort-by (comp str :ident) (vals attributes))]
                    {:ident       (:ident a)
                     :type        (type-of (:ident a))
                     :per-value   (per-value a)
                     :value-type  (:value-type a)
                     :cardinality (:cardinality a)
                     :unique      (:unique a)
                     :component   (:component a)
                     :indexed     (:indexed a)
                     :entities    (summary (:entities a))
                     :values      (summary (:values a))})
   :references    (:references schema)
   :shared-values (:shared-values schema)})
