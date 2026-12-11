(ns sketching.databases
  "The two databases the demo browses, and the commands that prepare them:

      clojure -X:mbrainz      sketches the MusicBrainz database bin/restore restored
      clojure -X:aws          loads resources/aws/account.edn and sketches it
      clojure -X:unsketched   prints the databases still to be prepared"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [datomic.api :as d]
            [sketching.sketches :as sketches]))

(def uris
  {"mbrainz" "datomic:dev://localhost:4334/mbrainz"
   "aws"     "datomic:dev://localhost:4334/aws"})

(defn connect-all
  "A connection to each database that exists, by name."
  []
  (into {} (for [[db-name uri] uris
                 :let [conn (try (d/connect uri) (catch Exception _ nil))]
                 :when conn]
             [db-name conn])))

(defn unsketched
  "Prints the name of each database that is missing or has attributes without sketches, for
  bin/start to prepare."
  [_]
  (let [conns (connect-all)]
    (doseq [db-name (keys uris)
            :let [conn (conns db-name)]
            :when (not (and conn (sketches/complete? (d/db conn))))]
      (println db-name))
    (shutdown-agents)
    (System/exit 0)))

(defn- finish [conn uri]
  (println "Sketched" (count (sketches/sketched-attributes (d/db conn))) "attributes in" uri)
  (shutdown-agents)
  (System/exit 0))

(defn mbrainz
  "Installs the sketches into the restored MusicBrainz database."
  [_]
  (let [uri (uris "mbrainz")
        conn (d/connect uri)]
    (sketches/install! conn)
    (finish conn uri)))

(defn delete-mbrainz
  "Deletes the MusicBrainz database, for bin/reset to restore it again."
  [_]
  (d/delete-database (uris "mbrainz"))
  (shutdown-agents)
  (System/exit 0))

(defn aws
  "Creates the aws database from resources/aws/account.edn and sketches it."
  [_]
  (let [uri (uris "aws")
        {:keys [schema tx-data]} (edn/read-string (slurp (io/resource "aws/account.edn")))]
    (d/delete-database uri)
    (d/create-database uri)
    (let [conn (d/connect uri)]
      @(d/transact conn schema)
      (doseq [batch (partition-all 200 tx-data)]
        @(d/transact conn batch))
      (sketches/install! conn)
      (finish conn uri))))
