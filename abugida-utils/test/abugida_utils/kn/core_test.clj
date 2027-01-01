(ns abugida-utils.kn.core-test
  (:require [clojure.test :refer :all]
            [abugida-utils.kn.core :refer :all]))

(deftest consonants-test
  (testing "consonants is same as consonants column of letters (grid)"
    (let [grid-consonants (for [row (drop 1 letters)]
                            (let [consonant (first row)]
                              consonant))]
      (dorun (map
               (fn [grid-c cons-c] (is (= grid-c cons-c)))
               grid-consonants
               consonants)))))

(deftest str->phonemes-test
  (testing "fn that converts a string into its phonemes"
    (are [x y]
      (= x y)
      ["ಬ್" "ಎ" "ಙ್" "ಗ್" "ಅ" "ಳ್" "ಊ" "ರ್" "ಉ"] (str->phonemes "ಬೆಂಗ\u200Cಳೂರು")
      )))

(deftest phonemes->str-test
  (testing "fn that converts a seq of phonemes into a string"
    (are [x y]
      (= x y)
      "ಬೆಂಗಳೂರು" (phonemes->str ["ಬ್" "ಎ" "ಙ್" "ಗ್" "ಅ" "ಳ್" "ಊ" "ರ್" "ಉ"])
      )))

(deftest phonemes->letters-test
  (testing "fn that conversta. seq of phonemes into a seq of normalized letters"
    (are [x y]
      (= x y)
      ["ಬೆ" "ಙ್" "ಗ" "ಳೂ" "ರು"] (phonemes->letters ["ಬ್" "ಎ" "ಙ್" "ಗ್" "ಅ" "ಳ್" "ಊ" "ರ್" "ಉ"])
      )))

(deftest str->letters-test
  (testing "fn that converts a string into normalized letters"
    (are [x y]
      (= x y)
      ["ಬೆ" "ಙ್" "ಗ" "ಳೂ" "ರು"] (str->letters "ಬೆಂಗ\u200Cಳೂರು")
      )))