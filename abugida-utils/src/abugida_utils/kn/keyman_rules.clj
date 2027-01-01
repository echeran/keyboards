(ns abugida-utils.kn.keyman-rules
  (:require [abugida-utils.kn.core :as kn]
            [clojure.java.io :as jio]
            [clojure.string :as string]))

(def phoneme-keyman-keyid-map
  (into (array-map)
        {
         ;; vowels
         "ಅ"  "[K_A]"
         "ಆ"  "[K_AA]"
         "ಇ"  "[K_I]"
         "ಈ"  "[K_II]"
         "ಉ"  "[K_U]"
         "ಊ"  "[K_UU]"
         "ಋ"  "[K_VOC_R]"
         "ೠ"  "[K_VOC_RR]"
         "ಎ"  "[K_E]"
         "ಏ"  "[K_EE]"
         "ಐ"  "[K_AI]"
         "ಒ"  "[K_O]"
         "ಓ"  "[K_OO]"
         "ಔ"  "[K_AU]"
         "అఁ" "[K_CHAND]"
         "ಅಂ" "[K_ANU]"
         "ಅಃ" "[K_VISAR]"

         ;; consonants
         "ಕ್" "[K_K]"
         "ಖ್" "[K_KH]"
         "ಗ್" "[K_G]"
         "ಘ್" "[K_GH]"
         "ಙ್" "[K_NG]"
         "ಚ್" "[K_C]"
         "ಛ್" "[K_CH]"
         "ಜ್" "[K_J]"
         "ಝ್" "[K_JH]"
         "ಞ್" "[K_NY]"
         "ಟ್" "[K_TT]"
         "ಠ್" "[K_TTH]"
         "ಡ್" "[K_DD]"
         "ಢ್" "[K_DDH]"
         "ಣ್" "[K_NN]"
         "ತ್" "[K_T]"
         "ಥ್" "[K_TH]"
         "ದ್" "[K_D]"
         "ಧ್" "[K_DH]"
         "ನ್" "[K_N]"
         "ಪ್" "[K_P]"
         "ಫ್" "[K_PH]"
         "ಬ್" "[K_B]"
         "ಭ್" "[K_BH]"
         "ಮ್" "[K_M]"
         "ಯ್" "[K_Y]"
         "ರ್" "[K_R]"
         "ಱ್" "[K_RR]"
         "ಲ್" "[K_L]"
         "ಳ್" "[K_LL]"
         ;;"ఴ్" "[K_LLL]"
         "ವ್" "[K_V]"
         "ಶ್" "[K_SH]"
         "ಷ್" "[K_SS]"
         "ಸ್" "[K_S]"
         "ಹ್" "[K_H]"
         }))

(def ^{:doc "When a pure consonant is followed by a vowel key press,
replace it with the C+V string"}
  cons-vowel-rules
  (for [c kn/consonants
        v kn/vowels]
    (let [v-key-id (get phoneme-keyman-keyid-map v)
          cv-str (kn/phonemes->str [c v])]
      (format "%s + %s > %s"
              (pr-str c)
              v-key-id
              (pr-str cv-str)))))

(def short-long-vowel-map
  (into (sorted-map)
        {"ಅ" "ಆ"
         "ಇ" "ಈ"
         "ಉ" "ಊ"
         "ಎ" "ಏ"
         "ಒ" "ಓ"}))

(def ^{:doc "When a short vowel is followed by the key press of the same vowel,
replace it with the corresponding long vowel.
This applies only to the initial vowel shape characters."}
  short-vowel-doubled-rules
  (for [[short-v long-v] short-long-vowel-map]
    (let [v-key-id (get phoneme-keyman-keyid-map short-v)]
      (format "%s + %s > %s"
              (pr-str short-v)
              v-key-id
              (pr-str long-v)))))

(def ^{:doc "When a C+V letter has a short vowel sound,
and is followed by a key press for the same short vowel sound,
then replace it with the C+V letter containing the corresponding long vowel sound."}
  cons-short-vowel-short-vowel-rules
  (for [c kn/consonants
        short-v (keys short-long-vowel-map)]
    (let [c-short-v-str (kn/phonemes->str [c short-v])
          v-key-id (get phoneme-keyman-keyid-map short-v)
          long-v (get short-long-vowel-map short-v)
          c-long-v-str (kn/phonemes->str [c long-v])]
      (format "%s + %s > %s"
              (pr-str c-short-v-str)
              v-key-id
              (pr-str c-long-v-str)))))

(def ^{:doc "Backspace rules: 1) For all C+V letters, replace with the C letter;
2) For all pure consonant (C) letters, remove the letter."}
  grapheme-cluster-bksp-rules
  (concat (for [c kn/consonants
                v kn/vowels]
            (let [cv-str (kn/phonemes->str [c v])]
              (format "%s + [K_BKSP] > %s"
                      (pr-str cv-str)
                      (pr-str c))))
          (for [c kn/consonants]
            (let [c-str (kn/phonemes->str [c])]
              (format "%s + [K_BKSP] > nul"
                      (pr-str c-str))))))

(def ^{:doc "Anusvara substitution rules: when a nasal C is followed by a corresponding plosive C,
then replace the nasal C with the anusvara sign."}
  anusvara-substitution-rules
  (for [[c-c-phonemes _] (sort kn/anusvara-mappings)]
    (let [[c-nasal c-plosive] c-c-phonemes
          c-plosive-key-id (get phoneme-keyman-keyid-map c-plosive)]
      (format "%s + %s > %s"
              (pr-str c-nasal)
              c-plosive-key-id
              (pr-str (str kn/unicode-anusvara-sign c-plosive))))))

(def ^{:doc "Anusvara: make an addition of an 'm' be represented as an anusvara.
Exception will be if it's following an anusvara,
which we would assume to be a previously inserted final m,
in which case we need to treat this as a double m.
This assumes that the typing is happening at the end of the word
(and not editing in middle of the word where broken assumptions surprise users)."}
  anusvara-as-final-m-rules
  (let [anusvara-as-vowel "ಅಂ"
        vowels-without-anusvara (remove #{anusvara-as-vowel} kn/vowels)]
    (concat
      ;; handle cases that deal with vowels but skipping over the vowel referred to as "ಅಂ"
      (for [v vowels-without-anusvara]
        (format "%s + %s > %s"
                (pr-str v)
                (get phoneme-keyman-keyid-map "ಮ್") ;; m key
                (pr-str (str v kn/unicode-anusvara-sign))))
      (for [c kn/consonants
            v vowels-without-anusvara]
        (let [cv-str (kn/phonemes->str [c v])]
          (format "%s + %s > %s"
                  (pr-str cv-str)
                  (get phoneme-keyman-keyid-map "ಮ್") ;; m key
                  (pr-str (str cv-str kn/unicode-anusvara-sign)))))
      ;; handle cases dealing with the vowel referred to as "ಅಂ"
      [(format "%s + %s > %s"
               (pr-str anusvara-as-vowel)
               (get phoneme-keyman-keyid-map "ಮ್") ;; m key
               (pr-str (kn/phonemes->str ["ಅ" "ಮ್" "ಮ್"])))]
      ;; handle cases that don't deal with vowels at all -- these don't really make sense,
      ;; but include for completeness's sake
      (for [c kn/consonants]
        (format "%s + %s > %s"
                (pr-str (str c kn/unicode-anusvara-sign))
                (get phoneme-keyman-keyid-map "ಮ್") ;; m key
                (pr-str (kn/phonemes->str [c "ಮ್" "ಮ್"])))))))

(def ^{:doc "Anusvara: replace a final anusvara with an 'm' when typing another key that's not
the 4 corresponding consonants. Do the replacement even when the next key is an 'm', since a double 'm'
is written without anusvara."}
  anusvara-final-replace-with-m-rules
  (concat
    (for [kbd-key-phoneme (remove #{"ಪ್" "ಫ್" "ಬ್" "ಭ್"} (keys phoneme-keyman-keyid-map))]
      (format "%s + %s > %s"
              (pr-str (str kn/unicode-anusvara-sign))
              (get phoneme-keyman-keyid-map kbd-key-phoneme)
              (pr-str (kn/phonemes->str ["ಮ್" kbd-key-phoneme]))))))

(def ^{:doc "Backspace rules for anusvara sign: when the corresponding plosive C after an anusvara nasal C is deleted,
then replace the anusvara sign with the nasal C that it represents."}
  anusvara-backspace-rules
  (for [[c-c-phonemes _] (sort kn/anusvara-mappings)]
    (let [[c-nasal c-plosive] c-c-phonemes]
      (format "%s + [K_BKSP] > %s"
              (pr-str (str kn/unicode-anusvara-sign c-plosive))
              (pr-str c-nasal)))))

(defn int->unicode-u-hex-str
  [^long i]
  (let [hex-str (Long/toHexString i)
        left-0-pad (if (<= 4 (count hex-str))
                     ""
                     (apply str (repeat (- 4 (count hex-str)) "0")))
        unicode-str (str "U+" left-0-pad (string/upper-case hex-str))]
    unicode-str))

(def defaults-per-key-rules
  (for [[phoneme phoneme-key-id] phoneme-keyman-keyid-map]
    (let [phoneme-chars (seq phoneme)
          phoneme-char-seq-rule-str (->> phoneme-chars
                                         (map long)
                                         (map int->unicode-u-hex-str)
                                         (string/join \space))]
      (format " + %s > %s"
              phoneme-key-id
              phoneme-char-seq-rule-str))))

(defn print-rules
  []
  (let [keyman-kbd-layout-lines (concat ["c pure consonant followed by short/long vowels"]
                                        cons-vowel-rules
                                        ["\n"]
                                        ["c short vowel x 2"]
                                        short-vowel-doubled-rules
                                        ["\n"]
                                        ["c C+short vowel + short vowel > C+long vowel"]
                                        cons-short-vowel-short-vowel-rules
                                        ["\n"]
                                        ["c any multi-code point or consonant-based grapheme cluster + backspace"]
                                        grapheme-cluster-bksp-rules
                                        ["\n"]
                                        ["c anusvara substitutions"]
                                        anusvara-substitution-rules
                                        ["\n"]
                                        ["c make final m as anusvara"]
                                        anusvara-as-final-m-rules
                                        ["\n"]
                                        ["c replace final anusvara with final m"]
                                        anusvara-final-replace-with-m-rules
                                        ["\n"]
                                        ["c grapheme cluster (incl anusvara) + backspace"]
                                        anusvara-backspace-rules
                                        ["\n"]
                                        ["c defaults per key"]
                                        defaults-per-key-rules)
        outdir (doto (jio/file "output" "kn" "rules")
                 (.mkdirs))
        outfile (jio/file outdir "keyman_rules.txt")]
    (with-open [writer (jio/writer outfile)]
      (doseq [line keyman-kbd-layout-lines]
        (. writer write line)
        (. writer write "\n"))
      (.flush writer))))