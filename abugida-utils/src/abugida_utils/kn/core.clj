(ns abugida-utils.kn.core
  (:require [clj-thamil.format :as f]
            [clojure.set :as set]
            [clojure.string :as string]))

(def vowels [
             "ಅ" ;; 0C85 ಅ KANNADA LETTER A
             "ಆ" ;; 0C86 ಆ KANNADA LETTER AA
             "ಇ" ;; 0C87 ಇ KANNADA LETTER I
             "ಈ" ;; 0C88 ಈ KANNADA LETTER II
             "ಉ" ;; 0C89 ಉ KANNADA LETTER U
             "ಊ" ;; 0C8A ಊ KANNADA LETTER UU
             "ಋ" ;; 0C8B ಋ KANNADA LETTER VOCALIC R
             "ೠ" ;; 0CE0 ೠ KANNADA LETTER VOCALIC RR
             ;;"ಌ" ;; 0C8C ಌ KANNADA LETTER VOCALIC L
             ;;"ೡ" ;; 0CE1 ೡ KANNADA LETTER VOCALIC LL
             "ಎ" ;; 0C8E ಎ KANNADA LETTER E
             "ಏ" ;; 0C8F ಏ KANNADA LETTER EE
             "ಐ" ;; 0C90 ಐ KANNADA LETTER AI
             "ಒ" ;; 0C92 ಒ KANNADA LETTER O
             "ಓ" ;; 0C93 ಓ KANNADA LETTER OO
             "ಔ" ;; 0C94 ಔ KANNADA LETTER AU
             "అఁ"
             "ಅಂ"
             "ಅಃ"])

(def unicode-consonant-base-characters [

                                        \u0C95 ;; 0C95 ಕ KANNADA LETTER KA
                                        \u0C96 ;; 0C96 ಖ KANNADA LETTER KHA
                                        \u0C97 ;; 0C97 ಗ KANNADA LETTER GA
                                        \u0C98 ;; 0C98 ಘ KANNADA LETTER GHA
                                        \u0C99 ;; 0C99 ಙ KANNADA LETTER NGA
                                        \u0C9A ;; 0C9A ಚ KANNADA LETTER CA
                                        \u0C9B ;; 0C9B ಛ KANNADA LETTER CHA
                                        \u0C9C ;; 0C9C ಜ KANNADA LETTER JA
                                        \u0C9D ;; 0C9D ಝ KANNADA LETTER JHA
                                        \u0C9E ;; 0C9E ಞ KANNADA LETTER NYA
                                        \u0C9F ;; 0C9F ಟ KANNADA LETTER TTA
                                        \u0CA0 ;; 0CA0 ಠ KANNADA LETTER TTHA
                                        \u0CA1 ;; 0CA1 ಡ KANNADA LETTER DDA
                                        \u0CA2 ;; 0CA2 ಢ KANNADA LETTER DDHA
                                        \u0CA3 ;; 0CA3 ಣ KANNADA LETTER NNA
                                        \u0CA4 ;; 0CA4 ತ KANNADA LETTER TA
                                        \u0CA5 ;; 0CA5 ಥ KANNADA LETTER THA
                                        \u0CA6 ;; 0CA6 ದ KANNADA LETTER DA
                                        \u0CA7 ;; 0CA7 ಧ KANNADA LETTER DHA
                                        \u0CA8 ;; 0CA8 ನ KANNADA LETTER NA
                                        \u0CAA ;; 0CAA ಪ KANNADA LETTER PA
                                        \u0CAB ;; 0CAB ಫ KANNADA LETTER PHA
                                        \u0CAC ;; 0CAC ಬ KANNADA LETTER BA
                                        \u0CAD ;; 0CAD ಭ KANNADA LETTER BHA
                                        \u0CAE ;; 0CAE ಮ KANNADA LETTER MA
                                        \u0CAF ;; 0CAF ಯ KANNADA LETTER YA
                                        \u0CB0 ;; 0CB0 ರ KANNADA LETTER RA
                                        \u0CB1 ;; 0CB1 ಱ KANNADA LETTER RRA
                                        \u0CB2 ;; 0CB2 ಲ KANNADA LETTER LA
                                        \u0CB3 ;; 0CB3 ಳ KANNADA LETTER LLA
                                        \u0CB5 ;; 0CB5 ವ KANNADA LETTER VA
                                        \u0CB6 ;; 0CB6 ಶ KANNADA LETTER SHA
                                        \u0CB7 ;; 0CB7 ಷ KANNADA LETTER SSA
                                        \u0CB8 ;; 0CB8 ಸ KANNADA LETTER SA
                                        \u0CB9 ;; 0CB9 ಹ KANNADA LETTER HA

                                        ])

(def
  ^{:private true
    :description "Unicode likes to call Indic abugida combining marks that indicate the vowel sound after a consonant as \"dependent vowel signs\"."}
  unicode-vowel-signs [

                       \u0CBE ;; ಾ KANNADA VOWEL SIGN AA
                       \u0CBF ;; ಿ KANNADA VOWEL SIGN I
                       \u0CC0 ;; ೀ KANNADA VOWEL SIGN II
                       \u0CC1 ;; ು KANNADA VOWEL SIGN U
                       \u0CC2 ;; ೂ KANNADA VOWEL SIGN UU
                       \u0CC3 ;; ೃ KANNADA VOWEL SIGN VOCALIC R
                       \u0CC4 ;; ೄ KANNADA VOWEL SIGN VOCALIC RR
                       \u0CC6 ;; ೆ KANNADA VOWEL SIGN E
                       \u0CC7 ;; ೇ KANNADA VOWEL SIGN EE
                       \u0CC8 ;; ೈ KANNADA VOWEL SIGN AI
                       \u0CCA ;; ೊ KANNADA VOWEL SIGN O
                       \u0CCB ;; ೋ KANNADA VOWEL SIGN OO
                       \u0CCC ;; ೌ KANNADA VOWEL SIGN AU
                       \u0C81 ;; ಁ KANNADA SIGN CANDRABINDU
                       \u0C82 ;; ಂ KANNADA SIGN ANUSVARA
                       \u0C83 ;; ಃ KANNADA SIGN VISARGA

                       ])

(def ^:private unicode-virama-sign \u0CCD ;; 0CCD "್" KANNADA SIGN VIRAMA
                                          ;; = halant (the preferred name)
  )

(def unicode-anusvara-sign \u0C82 ;; ಂ KANNADA SIGN ANUSVARA
  )

(defn- vowel->index
  [vowel]
  (let [vowel-index-entries (map-indexed #(vector %2 %1) (cons nil vowels))
        vowel-index-map (into {} vowel-index-entries)]
    (or (get vowel-index-map (str vowel)) -1)))

(defn- vowel-mapping-ordering-comparator
  [v1 v2]
  (let [v1-idx (vowel->index v1)
        v2-idx (vowel->index v2)]
    (compare v1-idx v2-idx)))

(def
  ^{:doc "a mapping of vowels (includes nil) to their corresponding Unicode combining mark character (or nil if not applicable)"}
  vowel->unicode-vowel-sign
  (into (sorted-map-by vowel-mapping-ordering-comparator)
        (zipmap (cons nil vowels)
                (cons unicode-virama-sign (cons nil unicode-vowel-signs)))))

(def ^:private grid-of-letter-mapping-entries
  (let [vowel-row (for [v vowels]
                    {v [v]})]
    (concat [(cons nil vowel-row)]
            (for [c unicode-consonant-base-characters]
              (into []
                    (for [vvs-entry vowel->unicode-vowel-sign]
                      (let [[vowel vowel-sign] vvs-entry
                            letter (str c vowel-sign)
                            phonemes [(str c unicode-virama-sign)
                                      vowel]
                            phonemes-without-nils (into [] (keep identity phonemes))]
                        {letter phonemes-without-nils})))))))

(def letters
  (into [] (for [row grid-of-letter-mapping-entries]
             (into [] (for [letter-entry row]
                        (when letter-entry
                          (key (first letter-entry))))))))

(def consonants
  (for [c unicode-consonant-base-characters]
    (str c unicode-virama-sign)))

(def phonemes
  (set (concat vowels
               consonants)))

(def ^:private consonant-conjuncts
  (for [c1 unicode-consonant-base-characters]
    (into []
          (for [c2 unicode-consonant-base-characters]
            (str c1
                 unicode-virama-sign
                 c2
                 unicode-virama-sign)))))

(def anusvara-mappings
  {["ಙ್" "ಕ್"] [unicode-anusvara-sign "ಕ್"]
   ["ಙ್" "ಖ್"] [unicode-anusvara-sign "ಖ್"]
   ["ಙ್" "ಗ್"] [unicode-anusvara-sign "ಗ್"]
   ["ಙ್" "ಘ್"] [unicode-anusvara-sign "ಘ್"]

   ["ಞ್" "ಚ್"] [unicode-anusvara-sign "ಚ್"]
   ["ಞ್" "ಛ್"] [unicode-anusvara-sign "ಛ್"]
   ["ಞ್" "ಜ್"] [unicode-anusvara-sign "ಜ್"]
   ["ಞ್" "ಝ್"] [unicode-anusvara-sign "ಝ್"]

   ["ಣ್" "ಟ್"] [unicode-anusvara-sign "ಟ್"]
   ["ಣ್" "ಠ್"] [unicode-anusvara-sign "ಠ್"]
   ["ಣ್" "ಡ್"] [unicode-anusvara-sign "ಡ್"]
   ["ಣ್" "ಢ್"] [unicode-anusvara-sign "ಢ್"]

   ["ನ್" "ತ್"] [unicode-anusvara-sign "ತ್"]
   ["ನ್" "ಥ್"] [unicode-anusvara-sign "ಥ್"]
   ["ನ್" "ದ್"] [unicode-anusvara-sign "ದ್"]
   ["ನ್" "ಧ್"] [unicode-anusvara-sign "ಧ್"]

   ["ಮ್" "ಪ್"] [unicode-anusvara-sign "ಪ್"]
   ["ಮ್" "ಫ್"] [unicode-anusvara-sign "ಫ್"]
   ["ಮ್" "ಬ್"] [unicode-anusvara-sign "ಬ್"]
   ["ಮ್" "ಭ್"] [unicode-anusvara-sign "ಭ್"]

   })

(def ^:private
  ^{:doc "a map of the substr (starting with the anusvara combining mark character followed by a consonant and vowel sign)
  to the 'normalized' seq of phoneme strs that are implicitly represented by the substr.
  this map is used to form a set of entries in str-to-phonemes-map"}
  get-anusvara-mappings-for-str-to-phonemes
  (let [anusvara-mappings-for-consonants-for-str-to-phonemes (for [entry anusvara-mappings]
                                                               (let [[phonemes str-chars] entry]
                                                                 [(apply str str-chars) phonemes]))
        anusvara-mappings-for-all-letters-for-str-to-phonemes (for [entry anusvara-mappings-for-consonants-for-str-to-phonemes
                                                                    vowel-entry vowel->unicode-vowel-sign]
                                                                (let [[s phonemes] entry
                                                                      [vowel-str combining-mark-char] vowel-entry
                                                                      new-string (->> (-> s
                                                                                          (butlast) ;; truncate the virama combining mark at the end of each consonant
                                                                                          (concat [combining-mark-char]))
                                                                                      (apply str))
                                                                      new-phonemes (->> (conj phonemes vowel-str)
                                                                                        (keep identity)
                                                                                        (into []))]
                                                                  [new-string new-phonemes]))]
    anusvara-mappings-for-all-letters-for-str-to-phonemes))

(def ^:private str-to-phonemes-map
  (let [anusvara-idx (->> unicode-vowel-signs
                          (map-indexed #(vec [%1 %2]))
                          (filter #(= unicode-anusvara-sign (second %)))
                          first
                          first)
        grid-of-letter-mapping-entries-without-anusvara (for [row grid-of-letter-mapping-entries]
                                                          (let [row-without-anusvara (concat (take anusvara-idx row)
                                                                                (drop (inc anusvara-idx) row))]
                                                            row-without-anusvara))
        final-mapping (-> (into {} (apply concat grid-of-letter-mapping-entries-without-anusvara))
                          (into get-anusvara-mappings-for-str-to-phonemes))]
    final-mapping))

(def ^:private
  ^{:doc "a trie of the individual letters in Telugu, whose terminus-attached values are sequences of each letter's phonemes -- this trie can be used in str->elems for directly splitting a word into its phonemes"}
  phoneme-trie (f/make-trie str-to-phonemes-map))

(defn str->phonemes
  "take a string and split it into its constituent Telugu phonemes"
  [s]
  (let [phonemes (f/str->elems phoneme-trie s)
        phonemes-without-joiner-chars (remove #{"\u200C" "\u200D"} phonemes)]
    phonemes-without-joiner-chars))

(def inverse-phoneme-map (set/map-invert str-to-phonemes-map))

;; TODO: refactor clj-thamil.format/phonemes->str to parameterize by inverse-phoneme-map

(defn phonemes->str
  "given a seq of phonemes, create a string where the phonemes are combined into their proper letters"
  [phoneme-seq]
  (let [concat-phoneme-str (apply str phoneme-seq)
        inverse-concat-phoneme-map (into {} (for [[k v] inverse-phoneme-map]
                                              [(apply str k) v]))
        inverse-concat-phoneme-trie (f/make-trie inverse-concat-phoneme-map)
        combined-phoneme-str (apply str (f/str->elems inverse-concat-phoneme-trie concat-phoneme-str))]
    combined-phoneme-str))

(def ^:private letter-to-phonemes-map
  (let [entries-flat-coll (apply concat grid-of-letter-mapping-entries)]
    (into {} entries-flat-coll)))

(def ^:private phonemes-to-letter-map (set/map-invert letter-to-phonemes-map))

(defn phonemes->letters
  "given a seq of phonemes, return the seq of letters after the phonemes are combined into a normalized version of the letters"
  [phoneme-seq]
  (let [concat-phoneme-str (apply str phoneme-seq)
        inverse-concat-phoneme-map (into {} (for [[k v] phonemes-to-letter-map]
                                              [(apply str k) v]))
        inverse-concat-phoneme-trie (f/make-trie inverse-concat-phoneme-map)
        letters-seq (f/str->elems inverse-concat-phoneme-trie concat-phoneme-str)]
    letters-seq))

;; TODO: create functions upstream in clj-thamil that accepts a sequence

(defn str->letters
  "Convert a string into a seq of normalized letters"
  [s]
  (-> s
      str->phonemes
      phonemes->letters))

(defn- letter-frequency-grid
  "For a given string, return the frequencies of the normalized letters of the string's text"
  [phonemes]
  (let [letter-seq (phonemes->letters phonemes)
        letter-frequency-map (frequencies letter-seq)]
    (string/join \newline (for [row letters]
                            (->> (map #(get letter-frequency-map % 0) row)
                                 (map (partial format "%4d"))
                                 (string/join \tab))))))

(defn- phoneme-freq-report
  [phonemes]
  (let [phoneme-freqs-map (frequencies phonemes)
        vowel-freqs (map #(get phoneme-freqs-map % 0) vowels)
        consonant-freqs (map #(get phoneme-freqs-map % 0) consonants)]
    (string/join \newline ["Vowel frequencies:"
                           (string/join \tab vowels)
                           (string/join \tab vowel-freqs)
                           ""
                           (str "Vowel sum: " (reduce + vowel-freqs))
                           \newline
                           "Consonant frequencies:"
                           (string/join \tab consonants)
                           (string/join \tab consonant-freqs)
                           ""
                           (str "Consonant sum: " (reduce + consonant-freqs))])))

(defn phoneme-letter-report
  [phonemes]
  (string/join \newline [(letter-frequency-grid phonemes)
                         \newline
                         (phoneme-freq-report phonemes)]))

(defn print-debug-letters
  [letters]
  (run! println (for [row letters]
                  (into [] row))))

(defn print-letters
  [letters]
  (println (string/join \newline (for [row letters]
                                   (string/join \tab row)))))

