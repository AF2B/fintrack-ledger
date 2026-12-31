-- | What a description is usually about, in the words of 'merchantOf'. Only what leaves no
-- doubt is here: a wrong category is worse than none.
module FinTrack.Ledger.Keyword
  ( usualCategory
  )
where

import Data.List (tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Category (Builtin (..))
import FinTrack.Direction (Direction (..))

-- | The category that the words of a store suggest. The longest keyword wins: @uber eats@ is
-- food, though @uber@ alone is transport.
usualCategory :: Direction -> Text -> Maybe Builtin
usualCategory direction merchant =
  listToMaybe
    [ category
    | size <- [longestKeyword, longestKeyword - 1 .. 1]
    , category <- mapMaybe (`Map.lookup` keywords) (runsOf size (Text.words merchant))
    ]
 where
  keywords = case direction of
    Income -> incomeKeywords
    Expense -> expenseKeywords

-- | How many words the longest keyword has.
longestKeyword :: Int
longestKeyword = 3

-- | Every run of so many words that follow each other.
runsOf :: Int -> [Text] -> [Text]
runsOf size names = [Text.unwords run | rest <- tails names, let run = take size rest, length run == size]

expenseKeywords, incomeKeywords :: Map Text Builtin
expenseKeywords = byKeyword expenseWords
incomeKeywords = byKeyword incomeWords

byKeyword :: [(Builtin, [Text])] -> Map Text Builtin
byKeyword lists = Map.fromList [(keyword, category) | (category, names) <- lists, keyword <- names]

-- | A store that sells everything says nothing about what was bought: it is in 'Other'.
expenseWords :: [(Builtin, [Text])]
expenseWords =
  [ (Other, ["mercado livre", "mercado pago"])
  , (Housing, ["aluguel", "condominio", "imobiliaria"])
  ,
    ( Bills
    ,
      [ "conta de agua"
      , "conta de luz"
      , "conta de gas"
      , "energia eletrica"
      , "enel"
      , "cemig"
      , "copel"
      , "sabesp"
      , "copasa"
      , "comgas"
      , "saneamento"
      , "internet"
      , "telefonica"
      , "vivo"
      , "claro"
      , "tim"
      ]
    )
  ,
    ( Groceries
    ,
      [ "mercado"
      , "supermercado"
      , "supermercados"
      , "hipermercado"
      , "mercadinho"
      , "hortifruti"
      , "sacolao"
      , "acougue"
      , "atacadao"
      , "assai"
      , "carrefour"
      , "pao de acucar"
      ]
    )
  ,
    ( Food
    ,
      [ "uber eats"
      , "ifood"
      , "restaurante"
      , "lanchonete"
      , "padaria"
      , "panificadora"
      , "pizzaria"
      , "hamburgueria"
      , "churrascaria"
      , "cafeteria"
      , "sorveteria"
      , "mcdonalds"
      , "burger king"
      ]
    )
  ,
    ( Transport
    ,
      [ "uber"
      , "cabify"
      , "taxi"
      , "combustivel"
      , "gasolina"
      , "posto"
      , "ipiranga"
      , "estacionamento"
      , "pedagio"
      , "sem parar"
      , "veloe"
      , "metro"
      , "onibus"
      , "bilhete unico"
      , "oficina"
      ]
    )
  ,
    ( Health
    ,
      [ "farmacia"
      , "drogaria"
      , "drogasil"
      , "droga raia"
      , "hospital"
      , "clinica"
      , "laboratorio"
      , "dentista"
      , "odontologia"
      , "psicologo"
      , "psicologa"
      , "plano de saude"
      , "posto de saude"
      ]
    )
  ,
    ( Education
    , ["escola", "faculdade", "universidade", "colegio", "curso", "livraria", "udemy", "alura"]
    )
  , (Children, ["creche", "bercario", "brinquedo", "brinquedos", "fralda", "fraldas"])
  ,
    ( Pets
    , ["petshop", "pet shop", "petz", "cobasi", "veterinario", "veterinaria", "clinica veterinaria"]
    )
  , (Clothing, ["renner", "riachuelo", "calcados", "roupa", "roupas", "sapataria"])
  ,
    ( Beauty
    ,
      [ "cabeleireiro"
      , "cabeleireira"
      , "barbearia"
      , "barbeiro"
      , "manicure"
      , "salao de beleza"
      , "perfumaria"
      ]
    )
  , (Leisure, ["cinema", "cinemark", "teatro", "ingresso", "ingressos", "steam", "playstation"])
  ,
    ( Subscription
    ,
      [ "netflix"
      , "spotify"
      , "amazon prime"
      , "disney"
      , "globoplay"
      , "deezer"
      , "youtube premium"
      , "google one"
      , "icloud"
      , "assinatura"
      ]
    )
  , (Travel, ["hotel", "pousada", "airbnb", "booking", "decolar", "passagem aerea"])
  , (Taxes, ["imposto", "iptu", "ipva", "irpf", "darf", "licenciamento"])
  , (Insurance, ["seguro", "seguradora"])
  , (Debts, ["emprestimo", "financiamento"])
  , (Investments, ["investimento", "investimentos", "cdb", "tesouro direto", "corretora"])
  ]

incomeWords :: [(Builtin, [Text])]
incomeWords =
  [ (Salary, ["salario", "folha de pagamento", "pro labore", "decimo terceiro"])
  , (ExtraIncome, ["freelance", "freela", "rendimento", "rendimentos", "dividendo", "dividendos"])
  ]
