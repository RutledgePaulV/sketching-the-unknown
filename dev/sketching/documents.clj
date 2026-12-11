(ns sketching.documents
  "JSON documents as Datomic entities, the way a collector loads API responses it has no
  schema for.

  Every level of a document gets its own namespace, a nested object is a component entity,
  and a list is a cardinality-many attribute:

      (entity \"aws.ec2.instance\" {\"InstanceId\" \"i-04af…\"
                                  \"State\"      {\"Name\" \"running\"}
                                  \"Tags\"       [{\"Key\" \"Name\" \"Value\" \"ci-runner-0\"}]})
      ;; => {:aws.ec2.instance/instance-id \"i-04af…\"
      ;;     :aws.ec2.instance/state       {:aws.ec2.instance.state/name \"running\"}
      ;;     :aws.ec2.instance/tags        [{:aws.ec2.instance.tags/key \"Name\"
      ;;                                     :aws.ec2.instance.tags/value \"ci-runner-0\"}]}

  Identifiers stay the strings the documents hold, so ARNs, ids and IP addresses join only
  by value."
  (:require [clojure.string :as str]))

(defn kebab
  "A PascalCase, camelCase or snake_case key in kebab-case: DNSName becomes dns-name and
  full_name full-name."
  [k]
  (-> k
      (str/replace #"([A-Z]+)([A-Z][a-z])" "$1-$2")
      (str/replace #"([a-z0-9])([A-Z])" "$1-$2")
      (str/replace "_" "-")
      (str/lower-case)))

(defn- attribute [ns k]
  (keyword ns (kebab k)))

(defn- nested-ns [ns k]
  (str ns "." (kebab k)))

(defn entity
  "`document` as transaction data under the namespace `ns`."
  [ns document]
  (into {}
        (for [[k v] document
              :when (not (and (sequential? v) (empty? v)))]
          [(attribute ns k)
           (cond
             (map? v)                               (entity (nested-ns ns k) v)
             (and (sequential? v) (map? (first v))) (mapv #(entity (nested-ns ns k) %) v)
             :else                                  v)])))

;; ---- schema

(defn- value-type [v]
  (cond
    (map? v)     :db.type/ref
    (string? v)  :db.type/string
    (int? v)     :db.type/long
    (double? v)  :db.type/double
    (boolean? v) :db.type/boolean))

(defn- shape
  "Every attribute `document` has under `ns`, with its value type and whether it holds a
  list."
  [ns document]
  (reduce-kv
    (fn [shapes k v]
      (let [many? (sequential? v)
            sample (if many? (first v) v)]
        (cond-> (assoc shapes (attribute ns k) {:type (value-type sample) :many? many?})
          (map? sample) (merge (apply merge (map #(shape (nested-ns ns k) %) (if many? v [v])))))))
    {}
    document))

(defn schema
  "Attribute definitions for `documents`, a map of namespace to the documents loaded under
  it. Nested objects are components; every other attribute is indexed."
  [documents]
  (let [shapes (apply merge-with
                      (fn [a b] (if (:type a) a b))
                      (for [[ns docs] documents doc docs] (shape ns doc)))]
    (for [[ident {:keys [type many?]}] (sort-by key shapes)]
      (cond-> {:db/ident       ident
               :db/valueType   type
               :db/cardinality (if many? :db.cardinality/many :db.cardinality/one)}
        (= :db.type/ref type)    (assoc :db/isComponent true)
        (not= :db.type/ref type) (assoc :db/index true)))))
