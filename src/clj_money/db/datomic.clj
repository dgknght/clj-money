(ns clj-money.db.datomic
  (:require [clojure.walk :refer [postwalk]]
            [clojure.pprint :refer [pprint]]
            [clojure.tools.logging :as log]
            [clojure.set :refer [rename-keys]]
            [datomic.api :as d-peer]
            [datomic.client.api :as d-client]
            [stowaway.datalog :as dtl]
            [clj-money.db :as db]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.entities.schema :as schema]
            [clj-money.otel :as otel]
            [clj-money.db.datomic.tasks :refer [apply-schema]]
            [clj-money.db.datomic.types :refer [coerce-id
                                                apply-coercions
                                                ->java-dates
                                                datomize]]
            [clj-money.db.datomic.queries :as queries]
            [clj-money.db.datomic.util :refer [->datoms]])
  (:import [io.opentelemetry.api.trace Span]))

(derive ::db/datomic-peer   ::service)
(derive ::db/datomic-client ::service)

(defprotocol DatomicAPI
  (transact [this tx-data options])
  (pull [this id])
  (pull-many [this ids])
  (query [this arg-map])
  (history [this entity-id attr])
  (reset [this]))

; TODO: Get this from the schema
(defn- bounding-where-clause
  [entity-type]
  {:pre [entity-type]}
  (case entity-type
    :account               '[?x :account/type ?account-type]
    :attachment            '[?x :attachment/image ?attachment-image]
    :budget                '[?x :budget/start-date ?budget-start-date]
    :budget-item           '[?x :budget-item/periods ?budget-item-periods]
    :commodity             '[?x :commodity/symbol ?commodity-symbol]
    :entity                '[?x :entity/name ?entity-name]
    :grant                 '[?x :grant/user ?grant-user]
    :identity              '[?x :identity/provider ?identity-provider]
    :image                 '[?x :image/uuid ?image-uuid]
    :import                '[?x :import/entity-name ?import-entity-name]
    :lot                   '[?x :lot/purchase-date ?lot-purchase-date]
    :lot-item              '[?x :lot-item/action ?lot-item-action]
    :lot-note              '[?x :lot-note/memo ?lot-note-memo]
    :price                 '[?x :price/value ?price-value]
    :reconciliation        '[?x :reconciliation/status ?reconciliation-status]
    :scheduled-transaction '[?x :scheduled-transaction/description ?scheduled-transaction-description]
    :transaction           '[?x :transaction/description ?transaction-description]
    :transaction-item      '[?x :transaction-item/action ?transaction-item-action]
    :account-item          '[?x :account-item/action ?account-item-action]
    :user                  '[?x :user/email ?user-email]
    :invitation            '[?x :invitation/recipient ?invitation-recipient]
    :cli-login             '[?x :cli-login/device-code ?cli-login-device-code]
    :passkey               '[?x :passkey/credential-id ?passkey-credential-id]
    :receipt-ingestion     '[?x :receipt-ingestion/status ?receipt-ingestion-status]
    :statement-ingestion   '[?x :statement-ingestion/status ?statement-ingestion-status]
    :mailbox               '[?x :mailbox/host ?mailbox-host]
    :bank-import           '[?x :bank-import/status ?bank-import-status]))

(defn- unbounded?
  [{:keys [where]}]
  (->> where
       (filter #(and (vector? %)
                     (keyword? (second %))))
       empty?))

(defn- ensure-bounding-where-clause
  [query entity-type]
  (if (unbounded? query)
    (update-in query
               [:where]
               (fnil conj '())
               (bounding-where-clause entity-type))
    query))

(defn- rearrange-query
  "Takes a simple datalog query and adjust the attributes
  to match the format expected by datomic."
  [query]
  (-> query
      (select-keys [:args])
      (assoc :query (dissoc query :args))))

(def ^:private recursion-keys
  {:account :account/parent})

(defn- recursion
  [{:keys [include-children? include-parents?]} entity-type]
  (when (or include-children? include-parents?)
    (if-let [k (recursion-keys entity-type)]
      (cond-> [k]
        include-parents? (conj :upward))
      (throw (IllegalArgumentException. (format "No recursion defined for entity type %s" entity-type))))))

(defn- criteria->query
  [criteria {:as opts
             :keys [count
                    nil-replacements]
             :or {nil-replacements {}}}]
  (let [m-type (or (:entity-type opts)
                   (util/entity-type criteria))]
    (-> {:find (if count
                 '[(count ?x)]
                 '[(pull ?x [*])])
         :in '[$]
         :args []}
        (queries/apply-criteria criteria
                                :target m-type
                                :coerce identity
                                :recursion (recursion opts m-type)
                                :nil-replacements (->java-dates nil-replacements)
                                :datalog/hints (:datalog/hints opts))
        (dtl/apply-options (dissoc opts :order-by :sort))
        (queries/apply-select (assoc opts :target m-type))
        (ensure-bounding-where-clause m-type)
        rearrange-query)))

(defmulti deconstruct util/entity-type)
(defmulti before-save util/entity-type)
(defmulti after-read util/entity-type)
(defmulti prepare-criteria util/entity-type)
(defmulti propagate-delete util/entity-type-dispatch)

(defmethod deconstruct :default [m] [m])
(defmethod before-save :default [m] m)
(defmethod after-read :default [m] m)
(defmethod prepare-criteria :default [c] c)
(defmethod propagate-delete :default [m _] [m])

(defmulti ^:private prep-for-put (fn [m _] (type m)))

(defmethod prep-for-put ::util/map
  [m _api]
  (let [m* (util/remove-nils m)
        nils (util/locate-nils m)]
    (cons (-> m*
              before-save
              ->java-dates
              (util/deep-rename-keys {:id :db/id}))
          (->> nils
               (filter #(get-in (-> m meta :clj-money.entities/before) %))
               ; A nil found inside a nested collection (e.g. :transaction/items)
               ; may belong to a brand-new component entity rather than one
               ; carried over from :before, in which case there's no :id to
               ; resolve and no explicit retraction is needed -- the attribute
               ; was simply never asserted on the new entity.
               (keep (fn [path]
                       (when-let [id (get-in m (concat (butlast path) [:id]))]
                         [:db/retract id (last path)])))))))

(def ^:private action-map
  {::db/add :db/add
   ::db/delete :db/retract})

; Here we expact that the datomic transaction has already been constructed
; like the following:
; [:db/add entity-id :user/given-name "John"]
;
; Potentially, it could also look like
; [::db/delete {:id 1 :user/given-name "John"}]
; in which case we want to turn it into
; [:db/retract 1]
(defmethod prep-for-put ::util/vector
  [[action & [{:keys [id]} :as args]] api]
  (if (= ::db/delete action)
    (->> (keys (ffirst (query api
                              {:query '[:find (pull ?x [*])
                                        :in $ ?x]
                               :args [id]})))
         (remove #(= :db/id %))
         (map #(vector :db/retract id %)))
    [(apply vector (action-map action action) args)]))


(defn- pass-through
  "Returns a fn that takes a single argument and if that
  argument is a vector, returns it unchanged (or wrapped in another
  vector if :plural is true). Otherwise it applies the given function f."
  [f & {:keys [plural]}]
  (fn [x]
    (if (vector? x)
      (if plural
        [x]
        x)
      (f x))))

(def ref-id (some-fn :id identity))

(def entity-ref-keys
  (->> schema/entities
       (mapcat (fn [[id {:keys [refs]}]]
                 (->> refs
                      (remove :component)
                      (map #(keyword (name id)
                                     (name (ref-id %)))))))
       set))

(defn- put*
  [entities {:keys [api]} {:keys [tx-meta]}]
  (let [prepped (->> entities
                     (map (pass-through #(util/+id % (comp str random-uuid))))
                     (mapcat (pass-through deconstruct :plural true))
                     (map (pass-through (datomize {:ref-keys entity-ref-keys})))
                     (mapcat #(prep-for-put % api))
                     vec)
        tx-data (cond-> prepped
                  tx-meta (conj (assoc tx-meta :db/id "datomic.tx")))
        {:keys [tempids]} (transact api tx-data {})]
    (->> prepped
         (map (comp #(tempids % %)
                    :db/id))
         (filter identity)
         (pull-many api)
         (map (comp after-read
                    apply-coercions
                    #(util/deep-rename-keys % {:db/id :id}))))))

; It seems that after an entire entity has been retracted, the id
; can still be returned
(def ^:private naked-id?
  (every-pred map?
              #(= 1 (count %))
              #(= :db/id (first (keys %)))))

(def ^:private present?
  (every-pred map?
              (complement naked-id?)))

(defn- presence
  [entity]
  (when (present? entity)
    entity))

(def ^:private id-criterion?
  (every-pred map-entry?
              (comp #(= :id %)
                    first)))

(def ^:private entity-criterion?
  (every-pred map-entry?
              (comp map? second)
              (comp :id second)))

(def ^:private self-reference?
  (every-pred map-entry?
              (comp ident? key) ; e.g. :account/allocations is keyed by ids
              (comp (partial = "_self")
                    (comp name key))))

(defn- entity-in-criterion?
  [x]
  (when (and (map-entry? x)
             (vector? (val x)))
    (let [[oper v] (val x)]
      (and (= :in oper)
           (every? util/entity-ref? v)))))

(defn- entity-not-equals-criterion?
  [x]
  (when (and (map-entry? x)
             (vector? (val x)))
    (let [[oper v] (val x)]
      (and (= :!= oper)
           (map? v)
           (:id v)))))

; this fn should be merged with datomize in the types ns
; {:id "101"}                 -> {:id 101}
; {:account/entity {:id 101}} -> {:account/entity 101}
; {:account/entity "_self"}
; {:account/entity [:in #{{:id 101} {:id 102}}]} -> {:account/entity [:in #{101 102}}
; {:account/entity [:!= {:id 101}]} -> {:account/entity [:!= 101}
(defn- normalize-criterion
  [x]
  (cond
    (id-criterion? x)
    (update-in x [1] coerce-id)

    (entity-criterion? x)
    (update-in x [1] select-keys [:id])

    (self-reference? x)
    (update-in x [1] select-keys [:id])

    (entity-in-criterion? x)
    (update-in x [1] (fn [c]
                       (update-in c [1] #(->> %
                                              (map :id)
                                              set))))

    (entity-not-equals-criterion? x)
    (update-in x [1] (fn [c]
                       (update-in c [1] :id)))
    :else x))

(defn- normalize-criteria
  [criteria]
  (postwalk normalize-criterion criteria))

(defn- ->vector
  [x]
  (if (sequential? x)
    (vec x)
    (vector x)))

(def ^:private reverse-refs
  "The reverse refs that :select-also can name, keyed by the attribute
  stowaway pulls them as. stowaway moves these into the entity's pull
  instead of adding a column to :find."
  {:transaction/_items :transaction-item/transaction})

(defn- extract-entity
  [{:keys [select-also]}]
  (let [pulled (set (vals reverse-refs))
        attributes (remove pulled (->vector select-also))]
    (if (seq attributes)
      (fn [[m & others]]
        (merge m (zipmap attributes others)))
      first)))

(defn- adjust-reverse-refs
  [m]
  (rename-keys m reverse-refs))

(defn- apply-limit
  [{:keys [limit]} vs]
  (if limit
    (take limit vs)
    vs))

(def ^:private after-read*
  (comp after-read
        apply-coercions
        (util/deep-rename-keys {:db/id :id})))

(defn- find*
  [id {:keys [api]}]
  (some-> (pull api id)
          presence
          after-read*))

(defn- find-many*
  [ids {:keys [api]}]
  (map after-read*
       (pull-many api ids)))

(defn- make-query
  [criteria options]
  (-> criteria
      normalize-criteria
      prepare-criteria
      ->java-dates
      (criteria->query options)))

(defn- select*
  [criteria {:as options :keys [count select]} {:keys [api]}]
  (let [qry (make-query criteria options)
        raw-result (query api qry)]

    (log/debugf "select %s -> %s"
                (entities/scrub-sensitive-data criteria)
                (entities/scrub-sensitive-data qry))

    (cond
      count
      (or (ffirst raw-result) 0)

      select
      (map #(zipmap select %) raw-result)

      :else
      (->> raw-result
           (map (extract-entity options))
           (remove naked-id?)
           (map (comp after-read*
                      adjust-reverse-refs))
           (util/apply-sort options)
           (apply-limit options)))))

(defn- update*
  [changes criteria {:keys [api]}]
  (let [target (util/single-ns changes)
        qry (rearrange-query
              (queries/apply-criteria '{:find [?x]
                                        :in [$]}
                                      criteria
                                      {:target target}))
        updates (->> (query api qry)
                     (map first)
                     (mapcat (fn [id]
                               (->datoms (assoc changes :id id)))))]
    (transact api updates {})))

(defn- delete*
  [entities {:keys [api] :as opts}]
  {:pre [(and (sequential? entities)
              (not-any? nil? entities))]}
  ; Discard the raw transact result (:db-before, :db-after, :tx-data, etc.)
  ; instead of returning it: it carries live Datomic index/database objects
  ; that aren't safe to walk (e.g. via wrap-decimals) or serialize, and the
  ; SQL backend's delete likewise returns nothing meaningful here.
  (transact api
            (->> entities
                 ; TODO: move this into the put* so that the propagations are
                 ; returned instead of executed
                 (mapcat #(propagate-delete % opts))
                 (mapv #(vector :db/retractEntity (:id %))))
            {})
  [])

(def ^:private dependency-attrs
  {:entity [:commodity/entity
            :account/entity
            :transaction/entity
            :scheduled-transaction/entity
            :grant/entity
            :budget/entity
            :receipt-ingestion/entity
            :statement-ingestion/entity
            :mailbox/entity]
   :commodity [:price/commodity
               :lot/commodity]
   :account [:reconciliation/account
             :lot/account ; probably redundant
             :bank-import/account]
   :lot [:lot-item/lot
         :lot-note/lots]
   :transaction [:attachment/transaction]})

(defn- referring-ids
  "Given an id and an attribute, return all ids that point
  to the given id via the given attribute"
  [id attr api]
  (mapcat identity
          (query api {:query {:find '[?x]
                              :in '[$ ?e]
                              :where [['?x attr '?e]]}
                      :args [id]})))

(defn- dependent-ids
  "Given an id and its entity type, return all of the items
  that reference the given id throughout the dependency graph."
  [entity-type id api]
  (mapcat (fn [a]
            (let [ids (referring-ids id a api)
                  t (keyword (namespace a))]
              (->> ids
                   (mapcat #(dependent-ids t % api))
                   (concat ids))))
          (dependency-attrs entity-type)))

(defn- purge*
  [{:keys [id] :as entity} {:keys [api]}]
  {:pre [(= :entity (util/entity-type entity))]}

  (let [tx-data (mapcat (juxt #(vector :db/retractEntity %)
                              #(hash-map :db/excise %))
                        (distinct (cons id (dependent-ids :entity id api))))]
    (transact api tx-data {})))

(defmulti init-api ::db/strategy)

(def ^:private history-query
  '[:find ?v ?tx-inst ?desc
    :in $ ?e ?a
    :where
    [?e ?a ?v ?tx true]
    [?tx :db/txInstant ?tx-inst]
    [(get-else $ ?tx :audit/description "") ?desc]])

(defmethod init-api :clj-money.db/datomic-peer
  [{:keys [uri] :as config}]
  (reify DatomicAPI
    (transact [_ tx-data options]
      @(apply d-peer/transact
              (d-peer/connect uri)
              tx-data
              (mapcat identity options)))
    (pull [_ id]
      (-> uri
          d-peer/connect
          d-peer/db
          (d-peer/pull '[*] id)))
    (pull-many [_ ids]
      (-> uri
          d-peer/connect
          d-peer/db
          (d-peer/pull-many '[*] ids)))
    (query [_ query-map]
      ; TODO: take in the as-of date-time
      (-> query-map
          (update-in [:args] #(cons (-> uri
                                        d-peer/connect
                                        d-peer/db)
                                    %))
          d-peer/qseq))
    (history [_ entity-id attr]
      (d-peer/q
        history-query
        (-> uri d-peer/connect d-peer/db d-peer/history)
        entity-id
        attr))
    (reset [_]
      (db/assert-test-db! uri)
      (d-peer/delete-database uri)
      (apply-schema config {:suppress-output? true}))))

(defmethod init-api :clj-money.db/datomic-client
  [{:as config :keys [db-name]}]
  (let [client (d-client/client config)
        conn (d-client/connect client {:db-name db-name})]
    (reify DatomicAPI
      (transact [_ tx-data options]
        (apply d-client/transact
               conn
               {:tx-data tx-data}
               (mapcat identity options)))
      (pull [_ id]
        (d-client/pull (d-client/db conn)
                       '[*]
                       id))
      (query [_ {:keys [query args]}]
        ; TODO: take in the as-of date-time
        (apply d-client/q
               query
               (cons (d-client/db conn) args)))
      (history [_ entity-id attr]
        (d-client/q
          {:query history-query
           :args [(d-client/history (d-client/db conn))
                  entity-id
                  attr]}))
      (reset [_]
        ; probably should not ever get here, as this is for unit tests only
        (db/assert-test-db! db-name)))))

(defn- observable-api
  [api]
  (reify DatomicAPI
    (transact [_ tx-data options]
      (otel/set-attribute (Span/current)
                          "datomic" "transact"
                          (pr-str (entities/scrub-sensitive-data tx-data)))
      (transact api tx-data options))
    (pull [_ id]
      (otel/set-attribute (Span/current)
                          "datomic" "pull"
                          (pr-str id))
      (pull api id))
    (pull-many [_ ids]
      (otel/set-attribute (Span/current)
                          "datomic" "pull-many"
                          (pr-str ids))
      (pull-many api ids))
    (query [_ qry]
      (otel/set-attribute (Span/current)
                          "datomic" "query"
                          (pr-str (entities/scrub-sensitive-data qry)))
      (query api qry))
    (history [_ entity-id attr]
      (otel/set-attribute (Span/current)
                          "datomic" "history"
                          (pr-str {:entity-id entity-id :attr attr}))
      (history api entity-id attr))
    (reset [_]
      (reset api))))

(defn- history*
  [entity-id attr {:keys [api]}]
  (->> (history api entity-id attr)
       (map (fn [[v tx-inst desc]]
              {:value       v
               :tx-instant  (.toInstant tx-inst)
               :description desc}))
       (sort-by :tx-instant)))

(defn- datomic-storage
  [api]
  (reify db/Storage
    (put [_ opts entities]  (put* entities {:api api} opts))
    (find [_ id]            (find* id {:api api}))
    (find-many [_ ids]      (find-many* ids {:api api}))
    (select [_ crit opts]   (select* crit opts {:api api}))
    (delete [_ entities]    (delete* entities {:api api}))
    (purge! [_ entity]      (purge* entity {:api api}))
    (update [_ changes criteria] (update* changes criteria {:api api}))
    (history [_ entity-id attr] (history* entity-id attr {:api api}))
    (close [_])
    (reset [this]           (reset api) this)))

(defmethod db/reify-storage ::service
  [config]
  (let [api (observable-api (init-api config))]
    (with-meta (db/tracing-storage
                 (datomic-storage api)
                 "datomic")
               {::api api})))

(defn q
  "Executes a query using the API of the current storage, which must be a
  Datomic storage"
  [qry & args]
  (let [api (-> (db/storage) meta ::api)]
    (when-not api
      (throw (ex-info "The current storage is not a Datomic storage" {})))
    (query api {:query qry :args args})))
