(ns sketching.entities
  "Entities as the browser shows them: a type from the implicit schema and a label a person
  can read.

  A JSON document loads as an entity whose nested objects are component entities. The
  document is the root of its components, and `parts` lists them all."
  (:require [clojure.string :as str]
            [datomic.api :as d]))

;; ---- documents

(defn- component? [db attribute]
  (:db/isComponent (d/entity db attribute)))

(defn owner
  "The entity that holds `e` through a component attribute."
  [db e]
  (some #(when (component? db (:a %)) (:e %))
        (d/datoms db :vaet e)))

(defn root
  "The top-level entity `e` belongs to: `e` itself unless a component attribute holds it."
  [db e]
  (if-let [o (owner db e)]
    (recur db o)
    e))

(defn parts
  "`e` and every entity it holds through component attributes, however deep."
  [db e]
  (loop [todo [e] found []]
    (if-let [[x & more] (seq todo)]
      (recur (into (vec more) (for [datom (d/datoms db :eavt x)
                                    :when (component? db (:a datom))]
                                (:v datom)))
             (conj found x))
      found)))

;; ---- types and labels

(defn type-of
  "The name of `e`'s type in the implicit schema."
  [schema db e]
  (some (:type-of schema) (keys (d/entity db e))))

(defn- schema-type [schema type-name]
  (first (filter #(= type-name (:name %)) (:types schema))))

(defn- name-tag
  "The value of `e`'s Name tag: a component holding key Name, the way AWS names a resource."
  [db e]
  (first (for [[attribute v] (d/entity db e)
               :when (component? db attribute)
               part (if (set? v) v [v])
               :let [fields (update-keys (into {} part) name)]
               :when (= "Name" (get fields "key"))]
           (get fields "value"))))

(defn- own-label
  "`e`'s Name tag, or else the value of its type's label attribute."
  [schema db e]
  (let [label-attribute (:label (schema-type schema (type-of schema db e)))
        v (or (name-tag db e)
              (some->> label-attribute (get (d/entity db e))))]
    (cond
      (coll? v) (str/join ", " (sort v))
      (some? v) (str v))))

(defn- noun
  "The last part of a type name: principal for aws.iam.role.assume-role-policy-document.statement.principal."
  [type-name]
  (-> type-name
      (str/replace #" \(.*\)$" "")
      (str/split #"\.")
      last))

(defn node
  "`e` as the browser shows it: its id, type and label.

  A component whose type has nothing to name it by is labelled by the document that holds it
  and its own type, as in `prod-deploy-payments › principal`, with its own label as detail."
  [schema db e]
  (let [type-name (type-of schema db e)
        own (own-label schema db e)
        top (if (:named? (schema-type schema type-name)) e (root db e))
        ident (:db/ident (d/entity db e))]
    (cond-> {:id    e
             :type  (or type-name (some-> ident namespace) "entity")
             :label (if (= top e)
                      (or own (some-> ident str) (str e))
                      (str (or (own-label schema db top) top) " › " (if type-name (noun type-name) "entity")))}
      (and own (not= top e)) (assoc :detail own))))
