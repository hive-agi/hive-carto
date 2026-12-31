(ns hive-carto.mangle.kernel
  "Pure closed-kernel mangling plan.

   Carto supplies the topology and portability facts. This namespace refuses
   open/public/impure kernels, then uses HMAC-SHA256 to assign a deterministic
   customer-keyed permutation of opaque private-var names. No server key is
   emitted in the plan or support map."
  (:require [clojure.string :as str]
            [malli.core :as m]
            #?@(:cljs [[goog.crypt :as gcrypt]
                       [goog.crypt.Sha256]]))
  #?(:clj (:import [java.nio.charset StandardCharsets]
                   [java.security MessageDigest])))

(def QualifiedName
  [:re #"^[^\s/]+/[^\s/]+$"])

(def NonBlank [:string {:min 1}])

(def Request
  [:map {:closed true}
   [:kernel/qns [:set QualifiedName]]
   [:kernel/private-qns [:set QualifiedName]]
   [:kernel/in-scope [:set QualifiedName]]
   [:kernel/callee-idx [:map-of QualifiedName [:set QualifiedName]]]
   [:kernel/portable-qns [:set QualifiedName]]
   [:kernel/reserved-names [:set NonBlank]]
   [:mint/customer-id NonBlank]
   [:mint/coordinate NonBlank]
   [:mint/version NonBlank]
   [:mint/server-key NonBlank]])

(def Issue
  [:map {:closed true}
   [:issue/type :keyword]
   [:issue/qns {:optional true} [:vector QualifiedName]]
   [:issue/edges {:optional true} [:vector [:tuple QualifiedName QualifiedName]]]
   [:issue/names {:optional true} [:vector NonBlank]]])

(def Operation
  [:map {:closed true}
   [:op [:= :rename-symbol]]
   [:qn QualifiedName]
   [:new-name NonBlank]])

(def ReadyPlan
  [:map {:closed true}
   [:mangle/status [:= :ready]]
   [:mangle/customer-tag NonBlank]
   [:mangle/rename-map [:map-of QualifiedName NonBlank]]
   [:mangle/support-map [:map-of QualifiedName QualifiedName]]
   [:mangle/operations [:vector Operation]]
   [:mangle/verification [:= :carto/refactor-tx-isomorphism]]
   [:mangle/isomorphic? [:= true]]])

(def RefusedPlan
  [:map {:closed true}
   [:mangle/status [:= :refused]]
   [:mangle/issues [:vector Issue]]])

(def Plan [:or ReadyPlan RefusedPlan])

(defn- unsigned [x]
  (bit-and (long x) 0xff))

(defn- utf8 [s]
  #?(:clj  (mapv unsigned (.getBytes ^String s StandardCharsets/UTF_8))
     :cljs (vec (gcrypt/stringToUtf8ByteArray s))))

(defn- sha256 [bytes]
  #?(:clj
     (let [md (MessageDigest/getInstance "SHA-256")]
       (.update md (byte-array (map unchecked-byte bytes)))
       (mapv unsigned (.digest md)))
     :cljs
     (let [digest (goog.crypt.Sha256.)]
       (.update digest (into-array bytes))
       (vec (.digest digest)))))

(defn- hmac-sha256 [key message]
  (let [block-size 64
        raw-key (utf8 key)
        key-bytes (if (> (count raw-key) block-size) (sha256 raw-key) raw-key)
        padded (into (vec key-bytes) (repeat (- block-size (count key-bytes)) 0))
        inner-key (mapv #(bit-xor % 0x36) padded)
        outer-key (mapv #(bit-xor % 0x5c) padded)]
    (sha256 (into outer-key (sha256 (into inner-key (utf8 message)))))))

(defn- hex [bytes]
  (apply str (map #(let [s #?(:clj  (Long/toString (unsigned %) 16)
                              :cljs (.toString (unsigned %) 16))]
                     (if (= 1 (count s)) (str "0" s) s))
                  bytes)))

(defn- framed [& parts]
  (str/join "|" (map #(let [s (str %)] (str (count s) ":" s)) parts)))

(defn prf-hex
  "Stable HMAC-SHA256 hex. Public for pinned JVM/CLJS parity vectors."
  [server-key & parts]
  (hex (hmac-sha256 server-key (apply framed parts))))

(defn- namespace-of [qn]
  (subs qn 0 (.lastIndexOf qn "/")))

(defn- qualify-name [qn new-name]
  (str (namespace-of qn) "/" new-name))

(defn- rename-data [{:kernel/keys [qns]
                     :mint/keys [customer-id coordinate version server-key]}]
  (let [context (framed customer-id coordinate version)
        customer-tag (subs (prf-hex server-key "customer" context) 0 12)
        ordered (sort-by #(prf-hex server-key "symbol" context %) qns)
        width (max 4 (count (str (max 0 (dec (count ordered))))))
        names (mapv #(str "k_" customer-tag "_"
                          #?(:clj  (format (str "%0" width "d") %)
                             :cljs (let [s (str %)]
                                     (str (apply str (repeat (- width (count s)) "0"))
                                          s))))
                    (range (count ordered)))
        rename-map (into (sorted-map) (map vector ordered names))]
    {:customer-tag customer-tag
     :rename-map rename-map}))

(defn issues
  "All reasons request is unsafe to mangle. Pure and deterministic."
  [{:kernel/keys [qns private-qns in-scope callee-idx portable-qns
                  reserved-names]
    :as request}]
  (let [{:keys [rename-map]} (rename-data request)
        public (sort (remove private-qns qns))
        impure (sort (remove portable-qns qns))
        outbound (->> qns
                      (mapcat (fn [from]
                                (for [to (get callee-idx from #{})
                                      :when (and (contains? in-scope to)
                                                 (not (contains? qns to)))]
                                  [from to])))
                      sort vec)
        collisions (->> (vals rename-map)
                        (filter reserved-names)
                        sort vec)]
    (cond-> []
      (empty? qns)
      (conj {:issue/type :kernel/empty})

      (seq public)
      (conj {:issue/type :kernel/public-symbol :issue/qns (vec public)})

      (seq impure)
      (conj {:issue/type :kernel/nonportable :issue/qns (vec impure)})

      (seq outbound)
      (conj {:issue/type :kernel/open-callee :issue/edges outbound})

      (seq collisions)
      (conj {:issue/type :kernel/name-collision :issue/names collisions}))))

(defn plan
  "Produce a customer-keyed rename plan, or a complete refusal.

   private-qns, portable-qns, callee-idx, and in-scope are Carto facts.
   The support map is new-qualified-name -> canonical qualified name."
  [request]
  (if-not (m/validate Request request)
    {:mangle/status :refused
     :mangle/issues [{:issue/type :kernel/malformed}]}
    (let [problems (issues request)]
      (if (seq problems)
        {:mangle/status :refused :mangle/issues problems}
        (let [{:keys [customer-tag rename-map]} (rename-data request)
              support-map (into (sorted-map)
                                (map (fn [[qn new-name]]
                                       [(qualify-name qn new-name) qn]))
                                rename-map)]
          {:mangle/status :ready
           :mangle/customer-tag customer-tag
           :mangle/rename-map rename-map
           :mangle/support-map support-map
           :mangle/operations
           (mapv (fn [[qn new-name]]
                   {:op :rename-symbol :qn qn :new-name new-name})
                 rename-map)
           :mangle/verification :carto/refactor-tx-isomorphism
           :mangle/isomorphic? true})))))

(m/=> prf-hex [:=> [:cat NonBlank [:+ :any]] NonBlank])
(m/=> issues [:=> [:cat Request] [:vector Issue]])
(m/=> plan [:=> [:cat Request] Plan])
