(ns fintrack.table
  "Reads the spreadsheets that people have: files of Excel, new and old, and of
   LibreOffice, texts with separators and the OFX statements of banks. It
   returns cells and what they mean as money and dates; what each column is for
   belongs to who calls it. It does no I/O: the whole file comes in memory.

   See fintrack.table.sheet for what a sheet is and for the failures."
  (:require
   [borba.railway :as railway]
   [fintrack.table.archive :as archive]
   [fintrack.table.binary :as binary]
   [fintrack.table.compound :as compound]
   [fintrack.table.document :as document]
   [fintrack.table.old-workbook :as old-workbook]
   [fintrack.table.plain :as plain]
   [fintrack.table.workbook :as workbook]))

(def ^:private explanations
  {:unreadable "não é uma planilha que o FinTrack consiga abrir"
   :protected  "a planilha tem senha: salve uma cópia sem senha"
   :too-long   "a planilha é longa demais: divida em arquivos menores"})

(defn read-sheets
  "Returns the visible sheets of a file, as a vector, or a failure. The content
   tells its kind, not the name: many banks give the name .xls to something
   else.
   - content: the whole file, a byte array"
  [content]
  (cond
    (binary/starts-with? content archive/signature)
    (let [container (archive/open-archive content)]
      (cond
        (railway/left? container)      container
        (document/document? container) (document/read-sheets container)
        :else                          (workbook/read-sheets container)))

    (binary/starts-with? content compound/signature)
    (old-workbook/read-sheets content)

    :else
    (plain/read-sheets content)))

(defn explain
  "Returns what a person reads when a whole file is wrong.
   - error: the :error of a failure"
  [error]
  (explanations error))
