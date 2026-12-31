(ns clj-money.lots
  "Reads lots along with the values that are derived from their lot items:

  :lot/shares-purchased - the shares acquired
  :lot/shares-owned     - the shares acquired, less those sold or transferred
  :lot/purchase-price   - the price at which the shares were acquired

  These aren't stored with the lot, so a lot read with clj-money.entities
  doesn't have them, and they can't be used in criteria."
  (:require [clj-money.util :as util]
            [clj-money.accounts :refer [acquisition?]]
            [clj-money.entities :as entities]))

(defn items
  "Returns the lot items for the given lots"
  [lots]
  (when (seq lots)
    ; Undoing a sale in Datomic used to leave the lot item behind, without
    ; its transaction. The transaction date criterion leaves those out.
    (entities/select {:lot-item/lot [:in (mapv util/->entity-ref lots)]
                      :transaction/transaction-date [:!= nil]}
                     :entity-type :lot-item)))

(defn- sum-shares
  [items]
  (transduce (map :lot-item/shares) + 0M items))

(defn- summarize
  [lot items]
  (let [{acquired true
         relinquished false} (group-by acquisition? items)
        shares-purchased (sum-shares acquired)]
    (cond-> (assoc lot
                   :lot/shares-purchased shares-purchased
                   :lot/shares-owned (- shares-purchased
                                        (sum-shares relinquished)))
      (seq acquired) (assoc :lot/purchase-price
                            (:lot-item/price (first acquired))))))

(defn append-summaries
  "Returns the lots with the values that are derived from their lot items"
  [lots]
  (let [items-by-lot (group-by (comp :id :lot-item/lot) (items lots))]
    (mapv #(summarize % (items-by-lot (:id %))) lots)))

(def ^:private open?
  (comp pos? :lot/shares-owned))

(defn select
  "Returns the lots matching the criteria, with the values that are derived
  from their lot items. Accepts the same options as clj-money.entities/select,
  except :limit, plus:

  :open? - when true, returns only the lots that still have shares"
  [criteria & {:as opts}]
  (cond->> (append-summaries
             (entities/select criteria (dissoc opts :open?)))
    (:open? opts) (filterv open?)))
