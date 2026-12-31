;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.go-init
  "The `hive.shape.go` IAddon: the Go tier, plugged into hive-shape.

   An ADAPTER, and nothing else. `initialize!` puts this library's descriptor
   into hive-shape's language-tier registry and `shutdown!` takes it back out;
   a consumer then reaches Go through hive-shape, never by naming this library.

   Depends on `hive.shape`, declared in the manifest, because the registry it
   writes to is that addon's extension point.

   The constructor is discovered from META-INF/hive-addons/hive-shape-go.edn.
   Thread-safe, idempotent. Registers nothing at load."
  (:require [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [hive-shape-go.descriptor :as d]
            [malli.core :as m]))

(def ^:private language
  "The key this tier registers under. The descriptor's own, never a second
   spelling of it."
  (:language d/descriptor))

(defn- ours?
  "True when the registry currently holds THIS library's tier for :go."
  []
  (= d/descriptor (tiers/tier language)))

(defn- make-addon
  "Create the Go-tier IAddon around constructor-time config."
  [_constructor-config]
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon

      (addon-id [_] "hive.shape.go")

      (addon-type [_] :native)

      (capabilities [_] #{:shape/lang-tier :health-reporting})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (try
            (tiers/register! d/descriptor)
            (reset! state {:initialized? true})
            {:success? true
             :errors []
             :metadata {:language language
                        :file-extensions (:extensions d/descriptor)
                        :entry-points (count (d/entry-symbols d/descriptor))}}
            (catch clojure.lang.ExceptionInfo e
              {:success? false
               :errors [(str "hive-shape-go could not register the Go tier: "
                             (ex-message e))]
               :metadata (ex-data e)}))))

      (shutdown! [_]
        ;; Retract only what this addon put there. A tier registered by
        ;; somebody else, with :replace?, is not ours to remove.
        (when (and (:initialized? @state) (ours?))
          (tiers/unregister! language))
        (reset! state {:initialized? false})
        nil)

      (tools [_] [])

      (excluded-tools [_] #{})

      (schema-extensions [_] {})

      (health [_]
        (cond
          (not (:initialized? @state))
          {:status :down :details {:reason "not initialized"}}

          (ours?)
          {:status :ok :details {:language language}}

          :else
          {:status :degraded
           :details {:reason "another tier holds this language"
                     :language language}}))

      (hooks [_] {}))))

(defn addon-ctor
  "Pure manifest constructor: config -> IAddon. The hive-addon mounter or host
   owns registration and lifecycle; hive-shape-go never self-registers."
  [config]
  (make-addon config))

(m/=> ours? [:=> [:cat] :boolean])
(m/=> addon-ctor [:=> [:cat [:maybe :map]]
                  [:fn {:error/message "an IAddon"} proto/addon?]])
