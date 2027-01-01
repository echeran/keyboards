(ns abugida-utils.kn.keyman-rules-test
  (:require [clojure.test :refer :all]
            [abugida-utils.kn.keyman-rules :refer :all]
            [abugida-utils.kn.core :as kn]))

(deftest phoneme-keyman-keyid-map-test
  (testing "keys of phoneme-keyman-keyid-map are the set of phonemes"
    (is (= kn/phonemes (set (keys phoneme-keyman-keyid-map))))))