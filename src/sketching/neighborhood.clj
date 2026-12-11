(ns sketching.neighborhood
  "Finding entities, and the entities around them.

  The sketches choose where to look: search skips every attribute whose value sketch rules
  the term out, and a neighborhood looks up an entity's values only in the attributes whose
  value sketches overlap the ones holding them. Every entity either returns comes from the
  data."
  (:require [datomic.api :as d]
            [sketching.entities :as entities]
            [sketching.theta :as theta]))

(def shown-per-link
  "The most entities one link names. Its total counts them all."
  12)

(defn- holders
  "The entities whose `attribute` holds `value`: through VAET for refs, AVET for indexed
  attributes, and AEVT for the rest."
  [schema db attribute value]
  (let [{:keys [value-type indexed]} (get-in schema [:attributes attribute])]
    (cond
      (= :db.type/ref value-type) (map :e (d/datoms db :vaet value attribute))
      indexed                     (map :e (d/datoms db :avet attribute value))
      :else                       (->> (d/datoms db :aevt attribute)
                                       (filter #(= value (:v %)))
                                       (map :e)))))

;; ---- search

(defn- readings
  "`text` as each value type it can be read as."
  [text]
  (merge {:db.type/string text}
         (when-let [n (parse-long text)] {:db.type/long n :db.type/ref n})
         (when-let [u (parse-uuid text)] {:db.type/uuid u})))

(defn search
  "Every attribute that could hold `text`, with the entities that do. An attribute whose
  value sketch is :absent for the term is never read. With `fold?`, a hit on a nested
  entity is the document that holds it.

      {:attribute :aws.ec2.instance/public-ip-address
       :membership :present            ; or :absent or :unknown, from the value sketch
       :total 1
       :entities [{:id 17592186045418 :type \"aws.ec2.instance\" :label \"ci-runner-0\"}]}"
  [schema db text fold?]
  (let [readings (readings text)
        lift (if fold? #(entities/root db %) identity)]
    (for [attribute (vals (:attributes schema))
          :let [value (get readings (:value-type attribute))]
          :when (some? value)
          :let [membership (theta/membership (:values attribute) value)
                found (when-not (= :absent membership)
                        (distinct (map lift (holders schema db (:ident attribute) value))))]]
      {:attribute  (:ident attribute)
       :membership membership
       :total      (count found)
       :entities   (map #(entities/node schema db %) (take shown-per-link found))})))

;; ---- neighborhoods
;;
;; A neighborhood is made of links. A link is one way of reaching other entities from the
;; center, and every entity it reaches is a match:
;;
;;   :out    the center's ref `attribute` points at the match
;;   :in     the match's ref `attribute` points at the center
;;   :value  the center's `via` attribute and the match's `attribute` hold the same value

(defn- link [relation attribute via matches]
  {:relation relation
   :attribute attribute
   :via via
   :matches matches})

(defn- scope
  "The entities a neighborhood of `e` starts from, and how it lifts what it reaches. Folded,
  `e` is a whole document: its own datoms and its parts', with every entity reached lifted
  to its document, and its own component attributes left out."
  [db e fold?]
  (if fold?
    {:members (entities/parts db e) :lift #(entities/root db %) :inside? :db/isComponent}
    {:members [e] :lift identity :inside? (constantly false)}))

(defn- outgoing [db {:keys [members lift inside?]}]
  (for [[attribute datoms] (group-by :a (mapcat #(d/datoms db :eavt %) members))
        :let [attribute (d/entity db attribute)]
        :when (and (= :db.type/ref (:db/valueType attribute)) (not (inside? attribute)))]
    (link :out (:db/ident attribute) nil
          (for [datom datoms] {:entity (lift (:v datom))}))))

(defn- incoming [db {:keys [members lift inside?]}]
  (for [[attribute datoms] (group-by :a (mapcat #(d/datoms db :vaet %) members))
        :let [attribute (d/entity db attribute)]
        :when (not (inside? attribute))]
    (link :in (:db/ident attribute) nil
          (for [datom datoms] {:entity (lift (:e datom))}))))

(defn- sharing
  "Links to the entities holding one of the scope's values in an attribute whose value sketch
  overlaps the one holding it. A value links only when at most `max-matches` other entities
  hold it, counted in the data."
  [schema db e {:keys [members lift]} max-matches]
  (let [limit (or max-matches ##Inf)
        found (for [member members
                    {[a b] :attributes} (:shared-values schema)
                    [mine theirs] [[a b] [b a]]
                    value (distinct (map :v (d/datoms db :eavt member mine)))
                    :let [others (cond->> (remove #{e} (distinct (map lift (holders schema db theirs value))))
                                   max-matches (take (inc limit)))]
                    :when (<= (count others) limit)
                    other others]
                {:via mine :attribute theirs :entity other :value value})]
    (for [[[via attribute] matches] (group-by (juxt :via :attribute) found)]
      (link :value attribute via (map #(select-keys % [:entity :value]) matches)))))

(defn- display
  "A matched value as text: strings as they are, anything else as Clojure prints it."
  [value]
  (if (string? value) value (pr-str value)))

(defn- shown
  "`link` naming its first `shown-per-link` entities, with the matches behind them and the
  count of every entity it reaches."
  [link]
  (let [reached (distinct (map :entity (:matches link)))
        named (set (take shown-per-link reached))]
    (assoc link
      :reached  (set reached)
      :entities (vec (take shown-per-link reached))
      :total    (count reached)
      :matches  (->> (:matches link)
                     (filter (comp named :entity))
                     distinct
                     (mapv #(update % :value (fn [v] (some-> v display))))))))

(def ^:private relation-order {:in 0 :out 1 :value 2})

(defn- grouped
  "`links` gathered by the type of the entities they reach and their relation, as the rows
  the browser lists."
  [links type-of-entity]
  (->> links
       (group-by (juxt #(type-of-entity (first (:entities %))) :relation))
       (map (fn [[[type relation] links]]
              {:type      type
               :relation  relation
               :total     (count (reduce into #{} (map :reached links)))
               :entities  (vec (distinct (mapcat :entities links)))
               :links     (map #(dissoc % :reached :entities) links)}))
       (sort-by (juxt (comp relation-order :relation) (comp - :total)))))

(defn neighborhood
  "`e` and the entities one link away from it.

  With `fold?`, `e` and everything it reaches are whole documents. `max-matches` limits the
  shared values that link to the ones at most that many other entities hold.

      {:center {:id 17592186045418 :type \"aws.ec2.instance\" :label \"ci-runner-0\"}
       :groups [{:type \"aws.ec2.subnet\" :relation :value :total 1 :entities [...]
                 :links [{:relation :value
                          :via :aws.ec2.instance/subnet-id
                          :attribute :aws.ec2.subnet/subnet-id
                          :total 1
                          :matches [{:entity 17592186045307 :value \"subnet-676a…\"}]}]}]
       :nodes  [...]}"
  [schema db e {:keys [fold? max-matches]}]
  (let [e (if fold? (entities/root db e) e)
        scope (scope db e fold?)
        links (->> (concat (outgoing db scope)
                           (incoming db scope)
                           (sharing schema db e scope max-matches))
                   (map shown)
                   (filter (comp pos? :total)))
        nodes (into {} (for [id (cons e (mapcat :entities links))]
                         [id (entities/node schema db id)]))]
    {:center (nodes e)
     :groups (grouped links (comp :type nodes))
     :nodes  (vals nodes)}))
