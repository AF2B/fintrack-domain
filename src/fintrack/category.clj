(ns fintrack.category
  "What an entry is about: one of the built-in categories, or one that a person
   created. A category is its code, the text that databases and services
   exchange: \"mercado\", or \"custom-\" and an identifier."
  (:require
   [fintrack.identifier :as identifier]
   [fintrack.text :as text]))

(def ^:private custom-prefix "custom-")

(def builtins
  "Every built-in category, in the order that a person sees them: what one
   spends, then what one receives, then the rest. One with :income only makes
   sense for money that comes in."
  [{:id "moradia" :label "Moradia" :icon "🏠"}
   {:id "contas" :label "Contas de casa" :icon "💡"}
   {:id "mercado" :label "Mercado" :icon "🛒"}
   {:id "alimentacao" :label "Alimentação" :icon "🍽️"}
   {:id "transporte" :label "Transporte" :icon "🚗"}
   {:id "saude" :label "Saúde" :icon "🏥"}
   {:id "educacao" :label "Educação" :icon "📚"}
   {:id "filhos" :label "Filhos" :icon "🧸"}
   {:id "pets" :label "Pets" :icon "🐾"}
   {:id "vestuario" :label "Vestuário" :icon "👕"}
   {:id "beleza" :label "Beleza" :icon "💇"}
   {:id "lazer" :label "Lazer" :icon "🎮"}
   {:id "assinatura" :label "Assinatura" :icon "📱"}
   {:id "viagem" :label "Viagem" :icon "✈️"}
   {:id "presentes" :label "Presentes" :icon "🎁"}
   {:id "impostos" :label "Impostos" :icon "🧾"}
   {:id "seguros" :label "Seguros" :icon "🛡️"}
   {:id "dividas" :label "Dívidas" :icon "💳"}
   {:id "investimentos" :label "Investimentos" :icon "📈"}
   {:id "salario" :label "Salário" :icon "💰" :income true}
   {:id "renda-extra" :label "Renda extra" :icon "💼" :income true}
   {:id "outro" :label "Outro" :icon "📦"}])

(def other
  "The category of what has no better one."
  "outro")

(def ^:private builtin-by-code
  (into {} (map (juxt :id identity)) builtins))

(defn builtin
  "Returns how a person sees a built-in category, or nil when it is not one.
   - category: the code of a category"
  [category]
  (builtin-by-code category))

(defn custom
  "Returns the code of a category that a person created.
   - id: its identifier, a UUID"
  [id]
  (str custom-prefix id))

(defn custom-id
  "Returns the identifier of a category that a person created, or nil when the
   category is built in.
   - category: the code of a category"
  [category]
  (some-> (text/without-prefix category custom-prefix)
          identifier/parse))

(defn parse
  "Returns the code of a category, or nil when a text does not name one.
   - text: what may be a code"
  [text]
  (when (string? text)
    (if (builtin text)
      text
      (some-> (custom-id text) custom))))
