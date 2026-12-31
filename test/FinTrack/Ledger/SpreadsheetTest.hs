module FinTrack.Ledger.SpreadsheetTest (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Either (rights)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import FinTrack.Calendar (Date)
import FinTrack.Category (Builtin (..), Category (..), Info (..), infoOf)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account (Account (..), Details (..))
import FinTrack.Ledger.Account qualified as Account
import FinTrack.Ledger.Category (OwnedCategory (..), allCategories)
import FinTrack.Ledger.Entry (Draft (..), Entry (..), check, signedAmount)
import FinTrack.Ledger.Review (UnknownAccount (..))
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Spreadsheet (write)
import FinTrack.Ledger.Spreadsheet.Reading
import FinTrack.Ledger.Suggestion (learn)
import FinTrack.Money qualified as Money
import FinTrack.Service.Problem (LineError (..), Place (..))
import FinTrack.Table.Writing (CellOut (..), SheetOut (..), workbook)
import Hedgehog (Property, annotateShow, assert, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "spreadsheets"
    [ testProperty "a written file reads back" writtenReadsBack
    , testProperty "whatever a file has, an accepted entry follows every rule" acceptedIsValid
    , testGroup
        "files of others"
        [testCase name (linesOf content >>= (@?= wanted)) | (name, content, wanted) <- filesOfOthers]
    , testGroup
        "nothing is guessed in silence"
        [ testCase name (problemsOf (encodeUtf8 content) @?= wanted) | (name, content, wanted) <- brokenFiles
        ]
    , testCase "a file typed by hand" $ do
        entries <-
          accepted . readPlain $
            excel
              "Lançamentos"
              [ map Label ["Valor", "Tipo", "Categoria", "Descrição", "Data"]
              , [Amount (cents 123_456), Label "Saída", Label "alimentação", Label "Mercado", Label "15/04/2026"]
              , []
              , map Label ["10", "Entrada", "Outro", "Pix", "2026-04-16"]
              ]
        map (\one -> (one.date, signedAmount one)) entries
          @?= [(date "2026-04-15", cents (-123_456)), (date "2026-04-16", cents 1_000)]
    , testCase "every problem is told" $
        problemsOf
          ( excel
              "Lançamentos"
              [ map Label ["Data", "Descrição", "Categoria", "Tipo", "Valor"]
              , map Label ["2026-04-01", "ok", "Outro", "Saída", "1"]
              , map Label ["2026-02-30", "x", "Outro", "Saída", "1"]
              , map Label ["2026-04-01", "", "", "?", "1,005"]
              ]
          )
          @?= [(3, "Data"), (4, "Descrição"), (4, "Tipo"), (4, "Valor")]
    , testCase "an old file of Excel has a sheet for each month" $ do
        content <- Bytes.readFile "test/data/months.xls"
        linesOfBytes content
          >>= ( @?=
                  [ (date "2026-01-10", "Aluguel", "moradia", -150_000, "")
                  , (date "2026-01-11", "Salário", "salario", 400_050, "")
                  , (date "2026-02-10", "Aluguel", "moradia", -150_000, "")
                  , (date "2026-02-11", "Salário", "salario", 400_050, "")
                  ]
              )
    , testCase "a problem tells its sheet" $ do
        content <- Bytes.readFile "test/data/problems.xls"
        either (map (\one -> (one.place, one.line, one.column))) (const []) (readPlain content)
          @?= [(InFile "abril.xlsx (Fevereiro)", 2, "Data")]
    , testCase "the category of the owner comes first" $ do
        let own =
              OwnedCategory
                { info = (infoOf Other){category = Custom (key 1), label = "Uber"} :: Info
                , isRemoved = False
                }
        entries <-
          accepted $
            readFrom
              (knowing (allCategories [own]) [])
              "a.csv"
              (encodeUtf8 "Data;Categoria;Valor\n01/04/2026;uber;1\n02/04/2026;gasolina;2\n")
        map (.category) entries @?= [Custom (key 1), Builtin Transport]
    , testCase "a sum says nothing about the sign of the others" $
        for_ [";Saldo;-15,00\n", ";Total;-15,00\n", "11/04/2026;Saldo do dia;-15,00\n"] $ \sumLine -> do
          entries <-
            accepted
              ( readPlain
                  (encodeUtf8 ("Data;Descrição;Valor\n10/04/2026;Bar;10,00\n11/04/2026;Feira;5,00\n" <> sumLine))
              )
          map (.direction) entries @?= [Expense, Expense]
    , testCase "a long description goes to the note" longDescription
    , testCase "an account is found by its name" accountByName
    , testGroup
        "an unknown account is read back from the note"
        [testCase name (unknownAccount note @?= wanted) | (name, note, wanted) <- notesWithAccounts]
    , testCase "an unknown account of a long line is read back" $ do
        let long = Text.replicate 201 "x"
        entries <-
          accepted
            (readPlain (encodeUtf8 ("Data;Descrição;Valor;Conta\n10/04/2026;" <> long <> ";-1;Nubank\n")))
        map (unknownAccount . (.note)) entries @?= [Just UnknownAccount{name = "Nubank", note = long}]
    , testCase "a large file is read in time" $ do
        let content =
              "Data;Descrição;Categoria;Tipo;Valor\n"
                <> Text.replicate 20_000 "15/04/2026;Compra;Mercado;Saída;1.234,56\n"
        entries <- accepted (readPlain (encodeUtf8 content))
        length entries @?= 20_000
    ]

type Line = (Date, Text, Text, Integer, Text)

knowing :: [OwnedCategory] -> [Account] -> Known
knowing categories accounts = Known{categories, accounts, suggestions = learn [] []}

readPlain :: ByteString -> Either [LineError] [Entry]
readPlain = readFrom (knowing (allCategories []) []) "abril.xlsx"

accepted :: Either [LineError] a -> IO a
accepted = either (assertFailure . show) pure

problemsOf :: ByteString -> [(Int, Text)]
problemsOf = either (map (\one -> (one.line, one.column))) (const []) . readPlain

linesOf :: Text -> IO [Line]
linesOf = linesOfBytes . encodeUtf8

linesOfBytes :: ByteString -> IO [Line]
linesOfBytes content = map lineOf <$> accepted (readPlain content)
 where
  lineOf one =
    ( one.date
    , one.description
    , Category.code one.category
    , Money.toInteger (signedAmount one)
    , one.note
    )

excel :: Text -> [[CellOut]] -> ByteString
excel name rows = LazyBytes.toStrict (workbook [SheetOut{name, widths = [], rows}])

writtenReadsBack :: Property
writtenReadsBack = property $ do
  descriptions <- forAll (Gen.list (Range.linear 1 5) (genText 60))
  checked <- forAll (mapM (fmap check . genDraft) descriptions)
  name <- forAll (genText 20)
  let named =
        either (const "Banco") (.name) (Account.check Details{name, initial = Money.zero, card = Nothing})
      accounts = [accountOf 1 "Outra conta qualquer" False, accountOf 2 named False]
      entries = rights checked
      file = LazyBytes.toStrict (write entries (allCategories [violin]) accounts)
  case entries of
    [] -> either (const (pure ())) (const failure) (readBack accounts file)
    _ : _ -> either (\problems -> annotateShow problems >> failure) (=== entries) (readBack accounts file)
 where
  violin =
    OwnedCategory
      { info = (infoOf Other){category = Custom (key 1), label = "Violão"} :: Info
      , isRemoved = False
      }
  readBack accounts = readFrom (knowing (allCategories [violin]) accounts) "a.xlsx"
  genDraft description = do
    note <- genText 40
    direction <- Gen.element [Income, Expense]
    amount <- genAmount
    day <- Gen.element (onDays 3_000 (date "2020-01-01"))
    account <- Gen.element [Nothing, Just (key 1), Just (key 2)]
    chosen <- Gen.element [Custom (key 1), Builtin Groceries]
    pure
      Draft
        { description
        , category = Just chosen
        , direction = Just direction
        , amount = cents amount
        , date = Just day
        , note
        , account
        }

accountOf :: Int -> Text -> Bool -> Account
accountOf identifier name isRemoved =
  Account
    { identifier = key (fromIntegral identifier)
    , details = Details{name, initial = Money.zero, card = Nothing}
    , isRemoved
    }

acceptedIsValid :: Property
acceptedIsValid = property $ do
  header <-
    forAll
      ( Gen.element
          [ "Data;Descrição;Valor"
          , "date,title,amount"
          , "Data;Entrada;Saída"
          , "Data;Categoria;Tipo;Valor;Conta"
          ]
      )
  rows <- forAll (Gen.list (Range.linear 0 4) (Gen.list (Range.linear 0 5) genCell))
  let separator = if Text.isInfixOf ";" header then ";" else ","
      content = Text.unlines (header : map (Text.intercalate separator) rows)
  case readPlain (encodeUtf8 content) of
    Left problems -> assert (not (null problems))
    Right entries -> do
      assert (not (null entries))
      map (check . draftOf) entries === map Right entries
 where
  genCell =
    Gen.choice
      [Gen.element ["01/04/2026", "2026-04-01", "-1,00", "10", "Saída", "Total", ""], genText 8]
  draftOf one =
    Draft
      { description = one.description
      , category = Just one.category
      , direction = Just one.direction
      , amount = one.amount
      , date = Just one.date
      , note = one.note
      , account = one.account
      }

longDescription :: IO ()
longDescription = do
  let long = Text.replicate 230 "ç"
      full = Text.replicate 1_000 "n"
      readLine description note =
        accepted
          ( readPlain
              (encodeUtf8 ("Data;Descrição;Valor;Obs\n10/04/2026;" <> description <> ";-1;" <> note <> "\n"))
          )
      noteOf description note = map (.note) <$> readLine description note
  readLine long "" >>= (@?= [Text.replicate 200 "ç"]) . map (.description)
  noteOf long "" >>= (@?= [long])
  noteOf long "x" >>= (@?= ["x · " <> long])
  -- What the person wrote comes first.
  noteOf long full >>= (@?= [full])
  noteOf (Text.take 200 long) "" >>= (@?= [""])

accountByName :: IO ()
accountByName =
  for_ cells $ \(cell, account, note) -> do
    entries <-
      accepted . readFrom (knowing (allCategories []) accounts) "a.csv" . encodeUtf8 $
        "Data;Descrição;Valor;Conta;Obs\n10/04/2026;Mercado;-1;" <> cell <> ";obs\n"
    map (\one -> (one.account, one.note)) entries @?= [(account, note)]
 where
  accounts =
    [ accountOf 1 "Itaú" True
    , accountOf 2 "Itaú" False
    , accountOf 3 "Itau" False
    , accountOf 4 "Banco velho" True
    ]
  cells =
    [ ("Itaú", Just (key 2), "obs")
    , (" ITAÚ ", Just (key 2), "obs")
    , ("itau", Just (key 3), "obs")
    , ("banco velho", Just (key 4), "obs")
    , ("Banco-Velho", Just (key 4), "obs")
    , ("", Nothing, "obs")
    , ("Nubank", Nothing, "obs · Conta no arquivo: Nubank")
    , ("12345-X", Nothing, "obs")
    ]

notesWithAccounts :: [(String, Text, Maybe UnknownAccount)]
notesWithAccounts =
  [ ("alone", "Conta no arquivo: Nubank", Just UnknownAccount{name = "Nubank", note = ""})
  ,
    ( "after a note"
    , "obs · Conta no arquivo: Nubank"
    , Just UnknownAccount{name = "Nubank", note = "obs"}
    )
  ,
    ( "after a category"
    , "obs · Categoria no arquivo: Casa · Conta no arquivo: A · B"
    , Just UnknownAccount{name = "A · B", note = "obs · Categoria no arquivo: Casa"}
    )
  , ("none", "obs", Nothing)
  , ("empty", "", Nothing)
  , ("without a name", "Conta no arquivo: ", Nothing)
  , ("in a sentence", "vi a Conta no arquivo: sumiu", Nothing)
  , ("too long for an account", "Conta no arquivo: " <> Text.replicate 41 "x", Nothing)
  ]

-- | Each one has the shape of a real file, with synthetic data.
filesOfOthers :: [(String, Text, [Line])]
filesOfOthers =
  [
    ( "typed by a person"
    , "Meus gastos;;;;\n;;;;\nDATA;O que;Categoria;Valor (R$);Obs.\n05/04/2026;;Supermercado;R$ 1.234,56;\n06/04/26;Salário;salario;5.000,00;abril\n07/04/2026;;Violino;10;corda\n;;Total;6.244,56;\n"
    ,
      [ (date "2026-04-05", "Supermercado", "mercado", -123_456, "")
      , (date "2026-04-06", "salario", "salario", 500_000, "abril")
      , (date "2026-04-07", "Violino", "outro", -1_000, "corda · Categoria no arquivo: Violino")
      ]
    )
  ,
    ( "account with signs"
    , "Data,Valor,Identificador,Descrição\n01/04/2026,-35.90,a-1,Padaria\n02/04/2026,1200.00,a-2,Pix recebido\n"
    ,
      [ (date "2026-04-01", "Padaria", "outro", -3_590, "")
      , (date "2026-04-02", "Pix recebido", "outro", 120_000, "")
      ]
    )
  ,
    ( "credit card"
    , "date,title,amount\n2026-04-01,Livraria,80.5\n2026-04-02,Estorno,-20\n"
    ,
      [ (date "2026-04-01", "Livraria", "outro", -8_050, "")
      , (date "2026-04-02", "Estorno", "outro", 2_000, "")
      ]
    )
  ,
    ( "credit card with its number"
    , "Data de Compra;Nome no Cartão;Final do Cartão;Categoria;Descrição;Parcela;Valor (em US$);Valor (em R$)\n01/04/2026;PESSOA;1234;Supermercados;Mercado;Única;15.10;80.50\n02/04/2026;PESSOA;1234;Outros;Pagamento;Única;0;-300.00\n03/04/2026;PESSOA;1234;Outros;Anuidade isenta;Única;0;0.00\n"
    ,
      [ (date "2026-04-01", "Mercado", "mercado", -8_050, "")
      , (date "2026-04-02", "Pagamento", "outro", 30_000, "")
      ]
    )
  ,
    ( "digital wallet"
    , "INITIAL_BALANCE;CREDITS;DEBITS;FINAL_BALANCE\n10,00;100,00;-50,00;60,00\n\nRELEASE_DATE;TRANSACTION_TYPE;REFERENCE_ID;TRANSACTION_NET_AMOUNT;PARTIAL_BALANCE\n01-04-2026;Pix recebido;1;100,00;110,00\n02-04-2026;Pix enviado;2;-50,00;60,00\n"
    ,
      [ (date "2026-04-01", "Pix recebido", "outro", 10_000, "")
      , (date "2026-04-02", "Pix enviado", "outro", -5_000, "")
      ]
    )
  ,
    ( "balance that is invested"
    , "data;lançamento;valor\n01/04/2026;PIX;-50,00\n01/04/2026;SALDO APLIC AUT MAIS;30,00\n"
    , [(date "2026-04-01", "PIX", "outro", -5_000, "")]
    )
  ,
    ( "only income, the oldest first"
    , "Data;Descrição;Valor;Saldo\n01/04/2026;Pix A;100,00;150,00\n02/04/2026;Pix B;30,00;180,00\n"
    ,
      [ (date "2026-04-01", "Pix A", "outro", 10_000, "")
      , (date "2026-04-02", "Pix B", "outro", 3_000, "")
      ]
    )
  ,
    ( "only income, the newest first"
    , "Data;Descrição;Valor;Saldo\n02/04/2026;Pix B;30,00;180,00\n01/04/2026;Pix A;100,00;150,00\n"
    ,
      [ (date "2026-04-02", "Pix B", "outro", 3_000, "")
      , (date "2026-04-01", "Pix A", "outro", 10_000, "")
      ]
    )
  ,
    ( "one income after the balance of before"
    , "Data;Descrição;Valor;Saldo\n31/03/2026;SALDO ANTERIOR;;50,00\n01/04/2026;Pix;100,00;150,00\n"
    , [(date "2026-04-01", "Pix", "outro", 10_000, "")]
    )
  ,
    ( "spending that lowers a balance"
    , "Data;Descrição;Valor;Saldo\n01/04/2026;Pão;10,00;90,00\n02/04/2026;Café;5,00;85,00\n"
    ,
      [ (date "2026-04-01", "Pão", "outro", -1_000, "")
      , (date "2026-04-02", "Café", "outro", -500, "")
      ]
    )
  ,
    ( "balance that explains nothing"
    , "Data;Descrição;Valor;Saldo\n01/04/2026;Pão;10,00;\n02/04/2026;Café;5,00;85,00\n"
    ,
      [ (date "2026-04-01", "Pão", "outro", -1_000, "")
      , (date "2026-04-02", "Café", "outro", -500, "")
      ]
    )
  ,
    ( "sum with another word"
    , "Data;Descrição;Categoria;Valor\n01/04/2026;Pão;Outro;5,00\n;Soma;;5,00\nTotais;;;5,00\n"
    , [(date "2026-04-01", "Pão", "outro", -500, "")]
    )
  ,
    ( "credit and debit"
    , "Extrato de conta corrente\nPeríodo: abril\n\nData;Histórico;Docto.;Crédito (R$);Débito (R$);Saldo (R$)\n31/03/2026;SALDO ANTERIOR;;;;100,00\n01/04/2026;PIX RECEBIDO;1;50,00;;150,00\n02/04/2026;CONTA DE LUZ;2;0,00;-30,25;119,75\n\nData;Histórico;Docto.;Crédito (R$);Débito (R$);Saldo (R$)\n03/04/2026;TARIFA;3;;5,00;114,75\nTotal;;;50,00;35,25;\nOs dados estão sujeitos a alteração\n"
    ,
      [ (date "2026-04-01", "PIX RECEBIDO", "outro", 5_000, "")
      , (date "2026-04-02", "CONTA DE LUZ", "outro", -3_025, "")
      , (date "2026-04-03", "TARIFA", "outro", -500, "")
      ]
    )
  ,
    ( "lines that moved no money"
    , "Data;Histórico;Valor\n01/04/2026;Tarifa isenta;0,00\n02/04/2026;Mercado;-10,00\n"
    , [(date "2026-04-02", "Mercado", "outro", -1_000, "")]
    )
  ,
    ( "credit and debit that moved no money"
    , "Data;Histórico;Crédito;Débito\n01/04/2026;Tarifa isenta;0,00;0,00\n02/04/2026;Mercado;;10,00\n"
    , [(date "2026-04-02", "Mercado", "outro", -1_000, "")]
    )
  ,
    ( "direction in one letter"
    , "Data;Lançamento;Valor;D/C\n01/04/2026;Compra;10,00;D\n02/04/2026;Depósito;20,00;C\n"
    ,
      [ (date "2026-04-01", "Compra", "outro", -1_000, "")
      , (date "2026-04-02", "Depósito", "outro", 2_000, "")
      ]
    )
  ,
    ( "type that is not the direction"
    , "Data;Tipo;Descrição;Valor\n01/04/2026;PIX;Aluguel;-900,00\n02/04/2026;TED;Salário;3.000,00\n"
    ,
      [ (date "2026-04-01", "Aluguel", "outro", -90_000, "")
      , (date "2026-04-02", "Salário", "outro", 300_000, "")
      ]
    )
  ,
    ( "in English"
    , "Date,Description,Category,Amount\n04/01/2026,Store,Groceries,\"1,234.56\"\n04/15/2026,Bus,Transport,2.50\n"
    ,
      [ (date "2026-04-01", "Store", "mercado", -123_456, "")
      , (date "2026-04-15", "Bus", "transporte", -250, "")
      ]
    )
  ,
    ( "page named as Excel"
    , "<table><tr><th>Data<th>Descrição<th>Valor<tr><td>01/04/2026<td>Mercado<td>-7,00</table>"
    , [(date "2026-04-01", "Mercado", "outro", -700, "")]
    )
  ]

brokenFiles :: [(String, Text, [(Int, Text)])]
brokenFiles =
  [ ("both columns filled", "Data;Descrição;Entrada;Saída\n01/04/2026;x;1;2\n", [(2, "Saída")])
  ,
    ( "income with minus"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n01/04/2026;x;Outro;Entrada;;;-1\n"
    , [(2, "Valor")]
    )
  , ("no known direction", "Data;Descrição;Tipo;Valor\n01/04/2026;x;PIX;1\n", [(2, "Tipo")])
  ,
    ( "three decimals"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n01/04/2026;x;Outro;Saída;;;1,005\n"
    , [(2, "Valor")]
    )
  ,
    ( "day that is missing"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n;x;Outro;Saída;;;1\n"
    , [(2, "Data")]
    )
  ,
    ( "not really a total"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n;Totalpass;Outro;Saída;;;1\n"
    , [(2, "Data")]
    )
  ,
    ( "not really a sum"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n;Somar;Outro;Saída;;;1\n"
    , [(2, "Data")]
    )
  ,
    ( "no amount"
    , "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n01/04/2026;x;Outro;Saída;;;\n"
    , [(2, "Valor")]
    )
  , ("no header", "a;b\n1;2\n", [(0, "nenhuma aba tem uma coluna de data e uma de valor")])
  , ("not a spreadsheet", "\0\1", [(0, "não é uma planilha que o FinTrack consiga abrir")])
  ]
