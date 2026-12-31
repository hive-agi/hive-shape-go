;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.go-init-test
  "The Go tier as an addon: what mounting it puts into hive-shape, and what
   unmounting it takes back out."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.descriptor :as d]
            [hive-shape-go.go-init :as init]))

(defn- clean-registry [f]
  (tiers/clear!)
  (try (f) (finally (tiers/clear!))))

(use-fixtures :each clean-registry)

;; =============================================================================
;; The descriptor answers to hive-shape's schema, not to a local copy
;; =============================================================================

(deftest the-descriptor-is-a-hive-shape-lang-tier
  (is (ls/valid-tier? d/descriptor))
  (is (nil? (ls/explain-tier d/descriptor)))
  (testing "and this library's own predicate is that same judgement"
    (is (d/valid-descriptor? d/descriptor))))

(deftest entry-symbols-comes-from-hive-shape
  (is (= (ls/entry-symbols d/descriptor)
         (d/entry-symbols d/descriptor))))

;; =============================================================================
;; Identity
;; =============================================================================

(deftest the-addon-identifies-itself-and-contributes-no-tool
  (let [a (init/addon-ctor {})]
    (is (proto/addon? a))
    (is (= "hive.shape.go" (proto/addon-id a)))
    (is (= :native (proto/addon-type a)))
    (is (contains? (proto/capabilities a) :shape/lang-tier))
    (is (empty? (proto/tools a)))
    (is (empty? (proto/hooks a)))
    (testing "an adapter contributes an entry to a registry, not a surface"
      (is (empty? (proto/schema-extensions a)))
      (is (empty? (proto/excluded-tools a))))))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(deftest initialize-registers-the-tier-into-hive-shape
  (let [a (init/addon-ctor {})]
    (is (nil? (tiers/tier :go)))
    (let [r (proto/initialize! a {})]
      (is (:success? r))
      (is (= :go (get-in r [:metadata :language])))
      (is (pos? (get-in r [:metadata :entry-points])))
      (is (= #{"go"} (get-in r [:metadata :file-extensions])))
      (testing ":metadata :extensions is the host's channel for {keyword fn} registrations, never file extensions"
        (is (not (contains? (:metadata r) :extensions)))))
    (is (= d/descriptor (tiers/tier :go)))
    (testing "and it is reachable by path, which is how a consumer asks"
      (is (= d/descriptor (tiers/tier-for-path "/src/acme/main.go")))
      (is (nil? (tiers/tier-for-path "/src/acme/core.clj"))))))

(deftest initialize-is-idempotent
  (let [a (init/addon-ctor {})]
    (proto/initialize! a {})
    (let [again (proto/initialize! a {})]
      (is (:success? again))
      (is (:already-initialized? again)))
    (is (= 1 (count (tiers/tiers))))))

(deftest shutdown-retracts-the-tier
  (let [a (init/addon-ctor {})]
    (proto/initialize! a {})
    (proto/shutdown! a)
    (is (nil? (tiers/tier :go)))
    (testing "and is safe to call again"
      (is (nil? (proto/shutdown! a))))))

(deftest shutdown-does-not-retract-a-tier-somebody-else-replaced
  (let [a     (init/addon-ctor {})
        other (assoc d/descriptor :extent 'someone.else/decl-extent)]
    (proto/initialize! a {})
    (tiers/register! other {:replace? true})
    (proto/shutdown! a)
    (is (= other (tiers/tier :go))
        "the addon retracts only the tier it put there")))

(deftest a-refused-registration-is-reported-not-thrown
  (let [a (init/addon-ctor {})]
    (tiers/register! (assoc d/descriptor :extent 'someone.else/decl-extent))
    (let [r (proto/initialize! a {})]
      (is (false? (:success? r)))
      (is (seq (:errors r)))
      (is (= :down (:status (proto/health a)))
          "a failed initialize! leaves the addon uninitialized"))))

;; =============================================================================
;; Health
;; =============================================================================

(deftest health-tracks-the-registry-not-just-the-flag
  (let [a (init/addon-ctor {})]
    (is (= :down (:status (proto/health a))))
    (proto/initialize! a {})
    (is (= :ok (:status (proto/health a))))
    (testing "another tier taking the language is degraded, not ok"
      (tiers/register! (assoc d/descriptor :extent 'someone.else/decl-extent)
                       {:replace? true})
      (is (= :degraded (:status (proto/health a)))))
    (proto/shutdown! a)
    (is (= :down (:status (proto/health a))))))
