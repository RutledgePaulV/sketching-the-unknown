(ns sketching.server
  "The browser, from resources/public, and the JSON API it reads. Every API request names
  its database with the db parameter.

      GET  /api/databases
      GET  /api/schema
      GET  /api/search        ?q=54.218.85.16&fold=true
      GET  /api/neighborhood  ?e=17592186045418&fold=true&max-matches=3
      GET  /api/entity        ?e=17592186045418
      GET  /api/compare       ?a=:release/artists&a-side=values&b=:artist/name&b-side=entities"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [datomic.api :as d]
            [ring.adapter.jetty :as jetty]
            [ring.middleware.content-type :refer [wrap-content-type]]
            [ring.middleware.params :refer [wrap-params]]
            [ring.middleware.resource :refer [wrap-resource]]
            [ring.util.response :as response]
            [sketching.databases :as databases]
            [sketching.neighborhood :as neighborhood]
            [sketching.schema :as schema]
            [sketching.theta :as theta]))

;; ---- answers that last until the database changes

(def ^:private cache (atom {}))

(defn- cached
  "`(f)`, computed once per database value and `k`."
  [db-name db k f]
  (let [key [db-name (d/basis-t db) k]]
    @(get (swap! cache (fn [m] (if (contains? m key) m (assoc m key (delay (f)))))) key)))

(defn- implicit-schema [db-name db]
  (cached db-name db :schema #(schema/describe db)))

;; ---- set algebra

(defn- exact-side
  "The entity ids or values of `attribute`'s datoms, read from the data."
  [db attribute side]
  (set (map (if (= :entities side) :e :v) (d/datoms db :aevt attribute))))

(defn- summary [sketch exact]
  (let [[lower upper] (theta/bounds sketch)]
    {:estimate (theta/estimate sketch)
     :lower    lower
     :upper    upper
     :exact    (count exact)}))

(defn compare-sides
  "Union, intersection and both differences of two sketches, each next to the exact answer
  from the data."
  [schema db a a-side b b-side]
  (let [sa (get-in schema [:attributes a a-side])
        sb (get-in schema [:attributes b b-side])
        ea (exact-side db a a-side)
        eb (exact-side db b b-side)]
    {:a            (summary sa ea)
     :b            (summary sb eb)
     :union        (summary (theta/union sa sb) (into ea eb))
     :intersection (summary (theta/intersection sa sb) (filter eb ea))
     :a-minus-b    (summary (theta/difference sa sb) (remove eb ea))
     :b-minus-a    (summary (theta/difference sb sa) (remove ea eb))}))

;; ---- HTTP

(defn- full-name
  "A keyword as its full name, namespace included and colon left off."
  [x]
  (if (keyword? x) (subs (str x) 1) x))

(defn- json-response [body]
  (-> (response/response (json/write-str (walk/postwalk full-name body)))
      (response/content-type "application/json")))

(defn- attribute-param [s]
  (keyword (str/replace-first s #"^:" "")))

(defn- api [conns]
  (fn [{:keys [request-method uri query-params]}]
    (let [db-name (get query-params "db" "mbrainz")
          db (some-> (conns db-name) d/db)
          schema #(implicit-schema db-name db)
          param (fn [k] (get query-params k))
          id-param #(parse-long (param "e"))
          fold? (= "true" (param "fold"))]
      (case [request-method uri]
        [:get "/"]
        (-> (response/resource-response "public/index.html")
            (response/content-type "text/html"))

        [:get "/api/databases"]
        (json-response (sort (keys conns)))

        [:get "/api/schema"]
        (json-response (schema/json-view (schema)))

        [:get "/api/search"]
        (json-response (neighborhood/search (schema) db (param "q") fold?))

        [:get "/api/neighborhood"]
        (json-response (neighborhood/neighborhood (schema) db (id-param)
                                                  {:fold?       fold?
                                                   :max-matches (some-> (param "max-matches") parse-long)}))

        [:get "/api/entity"]
        (json-response (d/pull db '[*] (id-param)))

        [:get "/api/compare"]
        (json-response (compare-sides (schema) db
                                      (attribute-param (param "a")) (keyword (param "a-side"))
                                      (attribute-param (param "b")) (keyword (param "b-side"))))

        (response/not-found "Not found")))))

(defn run
  "Serves the browser at http://localhost:`port`."
  [{:keys [port] :or {port 8080}}]
  (let [conns (databases/connect-all)]
    (println (str "Browsing " (str/join " and " (keys conns)) " at http://localhost:" port))
    (jetty/run-jetty (-> (api conns)
                         (wrap-resource "public")
                         wrap-content-type
                         wrap-params)
                     {:port port :join? true})))
