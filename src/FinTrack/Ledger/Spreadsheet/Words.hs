-- | The words that people and banks use in their spreadsheets, as
-- 'FinTrack.Table.Name.fold' writes them.
module FinTrack.Ledger.Spreadsheet.Words
  ( entriesSheet

    -- * Columns
  , Column (..)
  , date
  , description
  , category
  , direction
  , amount
  , credit
  , debit
  , note
  , balance
  , account

    -- * Cells
  , directionNamed
  , categoryNamed
  , isBalance
  , isTotal
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Category (Builtin (..))
import FinTrack.Direction (Direction (..))
import FinTrack.Table.Header (Names)
import FinTrack.Table.Name (fold)

-- | The sheet that has the entries in the files of FinTrack.
entriesSheet :: Text
entriesSheet = "Lançamentos"

-- | What a column is for.
data Column = Column
  { usual :: Text
  -- ^ how the files of FinTrack name it
  , names :: Names
  -- ^ every name that it may have. When a file has two of them, the first one here wins.
  }

-- | The day of the entry.
date :: Column
date =
  Column
    "Data"
    [ "data"
    , "date"
    , "dia"
    , "dt"
    , "data lancamento"
    , "data do lancamento"
    , "data de lancamento"
    , "data mov"
    , "data movimento"
    , "data movimentacao"
    , "data da movimentacao"
    , "data do movimento"
    , "data transacao"
    , "data da transacao"
    , "data compra"
    , "data da compra"
    , "data de compra"
    , "data operacao"
    , "data da operacao"
    , "data pagamento"
    , "data do pagamento"
    , "data de pagamento"
    , "data hora"
    , "data e hora"
    , "transaction date"
    , "posted date"
    , "vencimento"
    , "data vencimento"
    , "data de vencimento"
    , "release date"
    ]

-- | What the entry is.
description :: Column
description =
  Column
    "Descrição"
    [ "descricao"
    , "description"
    , "title"
    , "titulo"
    , "historico"
    , "lancamento"
    , "lancamentos"
    , "estabelecimento"
    , "nome"
    , "item"
    , "memo"
    , "detalhes"
    , "detalhe"
    , "movimentacao"
    , "transacao"
    , "favorecido"
    , "merchant"
    , "payee"
    , "name"
    , "referencia"
    , "transaction type"
    ]

-- | The category, by its name.
category :: Column
category =
  Column
    "Categoria"
    [ "categoria"
    , "category"
    , "categorias"
    , "grupo"
    , "classificacao"
    , "categoria da despesa"
    , "categoria de despesa"
    , "tipo de gasto"
    , "tipo de despesa"
    ]

-- | Whether it is income or expense, in a word.
direction :: Column
direction =
  Column
    "Tipo"
    [ "tipo"
    , "type"
    , "natureza"
    , "entrada saida"
    , "entrada ou saida"
    , "receita despesa"
    , "d c"
    , "c d"
    , "dc"
    , "debito credito"
    , "credito debito"
    , "tipo de lancamento"
    , "tipo lancamento"
    , "tipo de movimento"
    , "tipo de transacao"
    , "operacao"
    ]

-- | The amount, with a sign or without.
amount :: Column
amount =
  Column
    "Valor"
    [ "valor"
    , "amount"
    , "value"
    , "valor r"
    , "valor em r"
    , "valor em reais"
    , "valor brl"
    , "valor total"
    , "valor final"
    , "valor pago"
    , "valor da compra"
    , "valor da transacao"
    , "quantia"
    , "montante"
    , "total"
    , "preco"
    , "price"
    , "transaction net amount"
    ]

-- | The amount of an income, in files with one column for each direction.
credit :: Column
credit =
  Column
    "Entrada"
    [ "entrada"
    , "entradas"
    , "credito"
    , "creditos"
    , "receita"
    , "receitas"
    , "valor credito"
    , "valor entrada"
    , "valor de entrada"
    , "deposito"
    , "depositos"
    , "credit"
    , "income"
    ]

-- | The amount of an expense, in files with one column for each direction.
debit :: Column
debit =
  Column
    "Saída"
    [ "saida"
    , "saidas"
    , "debito"
    , "debitos"
    , "despesa"
    , "despesas"
    , "gasto"
    , "gastos"
    , "valor debito"
    , "valor saida"
    , "valor de saida"
    , "retirada"
    , "retiradas"
    , "debit"
    , "expense"
    ]

-- | What the person wrote about it.
note :: Column
note =
  Column
    "Notas"
    [ "notas"
    , "nota"
    , "observacao"
    , "observacoes"
    , "obs"
    , "anotacao"
    , "anotacoes"
    , "comentario"
    , "comentarios"
    , "note"
    , "notes"
    ]

-- | What was left in the account. It tells what the sign of an amount means, and is no entry.
balance :: Column
balance =
  Column
    "Saldo"
    ["saldo", "saldo do dia", "saldo dia", "saldo apos lancamento", "saldo atual", "balance"]

-- | The account of the entry, by its name.
account :: Column
account =
  Column
    "Conta"
    [ "conta"
    , "nome da conta"
    , "conta bancaria"
    , "conta cartao"
    , "conta ou cartao"
    , "account"
    , "account name"
    ]

-- | The direction that a cell names.
directionNamed :: Text -> Maybe Direction
directionNamed text = Map.lookup (fold text) directions

directions :: Map Text Direction
directions =
  meanings
    [
      ( Income
      ,
        [ "entrada"
        , "entradas"
        , "receita"
        , "receitas"
        , "credito"
        , "credit"
        , "c"
        , "e"
        , "r"
        , "income"
        , "ganho"
        , "recebimento"
        , "recebido"
        , "deposito"
        , "in"
        ]
      )
    ,
      ( Expense
      ,
        [ "saida"
        , "saidas"
        , "despesa"
        , "despesas"
        , "debito"
        , "debit"
        , "d"
        , "s"
        , "expense"
        , "gasto"
        , "gastos"
        , "pagamento"
        , "pago"
        , "compra"
        , "out"
        ]
      )
    ]

-- | The built-in category that other programs and people call by this name.
categoryNamed :: Text -> Maybe Builtin
categoryNamed text = Map.lookup (fold text) categories

categories :: Map Text Builtin
categories =
  meanings
    [ (Housing, ["casa", "aluguel", "condominio", "habitacao", "rent", "housing"])
    ,
      ( Bills
      , ["contas", "conta", "luz", "agua", "gas", "energia", "internet", "telefone", "celular", "utilities"]
      )
    , (Groceries, ["supermercado", "supermercados", "feira", "hortifruti", "groceries"])
    , (Food, ["comida", "restaurante", "restaurantes", "lanche", "refeicao", "delivery", "food"])
    ,
      ( Transport
      ,
        [ "transportes"
        , "combustivel"
        , "gasolina"
        , "uber"
        , "carro"
        , "veiculo"
        , "estacionamento"
        , "transport"
        ]
      )
    , (Health, ["farmacia", "medico", "remedio", "remedios", "plano de saude", "academia", "health"])
    , (Education, ["escola", "faculdade", "curso", "cursos", "livros", "education"])
    , (Children, ["filho", "crianca", "criancas", "kids"])
    , (Pets, ["pet", "animais", "veterinario"])
    , (Clothing, ["roupa", "roupas", "calcados", "clothing"])
    , (Beauty, ["beleza e cuidados", "cuidados pessoais", "salao", "barbearia", "cosmeticos"])
    , (Leisure, ["entretenimento", "diversao", "cinema", "entertainment", "leisure"])
    , (Subscription, ["assinaturas", "streaming", "subscriptions"])
    , (Travel, ["viagens", "hotel", "passagens", "travel"])
    , (Gifts, ["presente", "doacao", "doacoes", "presentes e doacoes", "gifts"])
    , (Taxes, ["imposto", "taxas", "tarifas", "tributos", "iof", "impostos e taxas", "taxes"])
    , (Insurance, ["seguro", "insurance"])
    , (Debts, ["divida", "emprestimo", "emprestimos", "financiamento", "juros", "dividas e emprestimos"])
    , (Investments, ["investimento", "poupanca", "aplicacao", "aplicacoes", "investments"])
    , (Salary, ["salarios", "ordenado", "13 salario", "decimo terceiro", "salary"])
    ,
      ( ExtraIncome
      , ["freelance", "freela", "bonus", "comissao", "outras receitas", "rendimento", "rendimentos"]
      )
    , (Other, ["outros", "outra", "outras", "diversos", "geral", "other", "others"])
    ]

-- | Whether a line of a statement tells the balance: it is not an entry.
isBalance :: Text -> Bool
isBalance text = fold text `Set.member` balances

balances :: Set Text
balances =
  Set.fromList
    [ "saldo"
    , "saldo anterior"
    , "saldo inicial"
    , "saldo final"
    , "saldo atual"
    , "saldo do dia"
    , "saldo dia"
    , "saldo parcial"
    , "saldo em conta"
    , "saldo disponivel"
    , "saldo bloqueado"
    , "saldo total"
    , "saldo total disponivel dia"
    , "saldo aplic aut mais"
    , "saldo da conta"
    , "s a l d o"
    ]

-- | Whether a text begins the line that sums the others. A whole word counts: @totalpass@ is
-- not a total.
isTotal :: Text -> Bool
isTotal text = any startsWith ["total", "totais", "soma"]
 where
  folded = fold text
  startsWith word = folded == word || (word <> " ") `Text.isPrefixOf` folded

-- | Turns lists, which are easy to read, into a search by word.
meanings :: [(meaning, [Text])] -> Map Text meaning
meanings lists = Map.fromList [(word, meaning) | (meaning, words') <- lists, word <- words']
