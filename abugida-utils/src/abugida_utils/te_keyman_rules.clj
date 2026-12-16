(ns abugida-utils.te-keyman-rules
  (:require [abugida-utils.te :as te]
            [clojure.java.io :as jio]
            [clojure.string :as string]))

(def ^:private phoneme-keyman-keyid-map
  (into (sorted-map)
        {
         ;; vowels
         "అ"  "[T_A]"
         "ఆ"  "[T_AA]"
         "ఇ"  "[T_I]"
         "ఈ"  "[T_II]"
         "ఉ"  "[T_U]"
         "ఊ"  "[T_UU]"
         "ఋ"  "[T_VOC_R]"
         "ౠ"  "[T_VOC_RR]"
         "ఎ"  "[T_E]"
         "ఏ"  "[T_EE]"
         "ఐ"  "[T_AI]"
         "ఒ"  "[T_O]"
         "ఓ"  "[T_OO]"
         "ఔ"  "[T_AU]"
         "అఁ" "[T_CHAND]"
         "అం" "[T_ANU]"
         "అః" "[T_VISAR]"

         ;; consonants
         "క్" "[T_K]"
         "ఖ్" "[T_KH]"
         "గ్" "[T_G]"
         "ఘ్" "[T_GH]"
         "ఙ్" "[T_NG]"
         "చ్" "[T_C]"
         "ఛ్" "[T_CH]"
         "జ్" "[T_J]"
         "ఝ్" "[T_JH]"
         "ఞ్" "[T_NY]"
         "ట్" "[T_TT]"
         "ఠ్" "[T_TTH]"
         "డ్" "[T_DD]"
         "ఢ్" "[T_DDH]"
         "ణ్" "[T_NN]"
         "త్" "[T_T]"
         "థ్" "[T_TH]"
         "ద్" "[T_D]"
         "ధ్" "[T_DH]"
         "న్" "[T_N]"
         "ప్" "[T_P]"
         "ఫ్" "[T_PH]"
         "బ్" "[T_B]"
         "భ్" "[T_BH]"
         "మ్" "[T_M]"
         "య్" "[T_Y]"
         "ర్" "[T_R]"
         "ఱ్" "[T_RR]"
         "ల్" "[T_L]"
         "ళ్" "[T_LL]"
         "ఴ్" "[T_LLL]"
         "వ్" "[T_V]"
         "శ్" "[T_SH]"
         "ష్" "[T_SS]"
         "స్" "[T_S]"
         "హ్" "[T_H]"
         }))

(def ^{:doc "When a pure consonant is followed by a vowel key press,
replace it with the C+V string"}
  cons-vowel-rules
  (for [c te/consonants
        v te/vowels]
    (let [v-key-id (get phoneme-keyman-keyid-map v)
          cv-str (te/phonemes->str [c v])]
      (format "%s + %s > %s"
              (pr-str c)
              v-key-id
              (pr-str cv-str)))))

(def short-long-vowel-map
  (into (sorted-map)
        {"అ" "ఆ"
         "ఇ" "ఈ"
         "ఉ" "ఊ"
         "ఎ" "ఏ"
         "ఒ" "ఓ"}))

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
  (for [c te/consonants
        short-v (keys short-long-vowel-map)]
    (let [c-short-v-str (te/phonemes->str [c short-v])
          v-key-id (get phoneme-keyman-keyid-map short-v)
          long-v (get short-long-vowel-map short-v)
          c-long-v-str (te/phonemes->str [c long-v])]
      (format "%s + %s > %s"
              (pr-str c-short-v-str)
              v-key-id
              (pr-str c-long-v-str)))))

(def ^{:doc "Backspace rules: 1) For all C+V letters, replace with the C letter;
2) For all pure consonant (C) letters, remove the letter."}
  grapheme-cluster-bksp-rules
  (concat (for [c te/consonants
                v te/vowels]
            (let [cv-str (te/phonemes->str [c v])]
              (format "%s + [K_BKSP] > %s"
                      (pr-str cv-str)
                      (pr-str c))))
          (for [c te/consonants]
            (let [c-str (te/phonemes->str [c])]
              (format "%s + [K_BKSP] > nul"
                      (pr-str c-str))))))

(def ^{:doc "Anusvara substitution rules: when a nasal C is followed by a corresponding plosive C,
then replace the nasal C with the anusvara sign."}
  anusvara-substitution-rules
  (for [[c-c-phonemes _] (sort te/anusvara-mappings)]
    (let [[c-nasal c-plosive] c-c-phonemes
          c-plosive-key-id (get phoneme-keyman-keyid-map c-plosive)]
      (format "%s + %s > %s"
              (pr-str c-nasal)
              c-plosive-key-id
              (pr-str (str te/unicode-anusvara-sign c-plosive))))))

(def ^{:doc "Anusvara: make an addition of an 'm' be represented as an anusvara.
Exception will be if it's following an anusvara,
which we would assume to be a previously inserted final m,
in which case we need to treat this as a double m.
This assumes that the typing is happening at the end of the word
(and not editing in middle of the word where broken assumptions surprise users)."}
  anusvara-as-final-m-rules
  (let [anusvara-as-vowel "అం"
        vowels-without-anusvara (remove #{anusvara-as-vowel} te/vowels)]
    (concat
      ;; handle cases that deal with vowels but skipping over the vowel referred to as "అం"
      (for [v vowels-without-anusvara]
        (format "%s + %s > %s"
                (pr-str v)
                (get phoneme-keyman-keyid-map "మ్") ;; m key
                (pr-str (str v te/unicode-anusvara-sign))))
      (for [c te/consonants
            v vowels-without-anusvara]
        (let [cv-str (te/phonemes->str [c v])]
          (format "%s + %s > %s"
                  (pr-str cv-str)
                  (get phoneme-keyman-keyid-map "మ్") ;; m key
                  (pr-str (str cv-str te/unicode-anusvara-sign)))))
      ;; handle cases dealing with the vowel referred to as "అం"
      [(format "%s + %s > %s"
               (pr-str anusvara-as-vowel)
               (get phoneme-keyman-keyid-map "మ్") ;; m key
               (pr-str (te/phonemes->str ["అ" "మ్" "మ్"])))]
      ;; handle cases that don't deal with vowels at all -- these don't really make sense,
      ;; but include for completeness's sake
      (for [c te/consonants]
        (format "%s + %s > %s"
                (pr-str (str c te/unicode-anusvara-sign))
                (get phoneme-keyman-keyid-map "మ్") ;; m key
                (pr-str (te/phonemes->str [c "మ్" "మ్"])))))))

(def ^{:doc "Anusvara: replace a final anusvara with an 'm' when typing another key that's not
the 4 corresponding consonants. Do the replacement even when the next key is an 'm', since a double 'm'
is written without anusvara."}
  anusvara-final-replace-with-m-rules
  (concat
    (for [kbd-key-phoneme (remove #{"ప్" "ఫ్" "బ్" "భ్"} (keys phoneme-keyman-keyid-map))]
      (format "%s + %s > %s"
              (pr-str (str te/unicode-anusvara-sign))
              (get phoneme-keyman-keyid-map kbd-key-phoneme)
              (pr-str (te/phonemes->str ["మ్" kbd-key-phoneme]))))))

(def ^{:doc "Backspace rules for anusvara sign: when the corresponding plosive C after an anusvara nasal C is deleted,
then replace the anusvara sign with the nasal C that it represents."}
  anusvara-backspace-rules
  (for [[c-c-phonemes _] (sort te/anusvara-mappings)]
    (let [[c-nasal c-plosive] c-c-phonemes]
      (format "%s + [K_BKSP] > %s"
              (pr-str (str te/unicode-anusvara-sign c-plosive))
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
        outdir (doto (jio/file "output" "te" "rules")
                 (.mkdirs))
        outfile (jio/file outdir "keyman_rules.txt")]
    (with-open [writer (jio/writer outfile)]
      (doseq [line keyman-kbd-layout-lines]
        (. writer write line)
        (. writer write "\n"))
      (.flush writer))))