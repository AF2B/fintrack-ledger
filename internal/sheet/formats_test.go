package sheet_test

import (
	"os"
	"strings"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/sheet"
)

// line is an entry as a test reads it: day, description, category, amount with
// the sign of its direction, and note.
type line struct{ date, description, category, amount, note string }

// Every file has the shape of a real one, with synthetic data.
func TestReadFilesOfOthers(t *testing.T) {
	tests := map[string]struct {
		content string
		want    []line
	}{
		"typed by a person": {
			"Meus gastos;;;;\n;;;;\nDATA;O que;Categoria;Valor (R$);Obs.\n" +
				"05/04/2026;;Supermercado;R$ 1.234,56;\n06/04/26;Salário;salario;5.000,00;abril\n" +
				"07/04/2026;;Violino;10;corda\n;;Total;6.244,56;\n",
			[]line{
				{"2026-04-05", "Supermercado", "mercado", "-1.234,56", ""},
				{"2026-04-06", "salario", "salario", "5.000,00", "abril"},
				{"2026-04-07", "Violino", "outro", "-10,00", "corda · Categoria no arquivo: Violino"},
			},
		},
		"account with signs": {
			"Data,Valor,Identificador,Descrição\n01/04/2026,-35.90,a-1,Padaria\n02/04/2026,1200.00,a-2,Pix recebido\n",
			[]line{
				{"2026-04-01", "Padaria", "outro", "-35,90", ""},
				{"2026-04-02", "Pix recebido", "outro", "1.200,00", ""},
			},
		},
		"credit card": {
			"date,title,amount\n2026-04-01,Livraria,80.5\n2026-04-02,Estorno,-20\n",
			[]line{
				{"2026-04-01", "Livraria", "outro", "-80,50", ""},
				{"2026-04-02", "Estorno", "outro", "20,00", ""},
			},
		},
		"credit card with its number": {
			"Data de Compra;Nome no Cartão;Final do Cartão;Categoria;Descrição;Parcela;Valor (em US$);Valor (em R$)\n" +
				"01/04/2026;PESSOA;1234;Supermercados;Mercado;Única;15.10;80.50\n" +
				"02/04/2026;PESSOA;1234;Outros;Pagamento;Única;0;-300.00\n" +
				"03/04/2026;PESSOA;1234;Outros;Anuidade isenta;Única;0;0.00\n",
			[]line{
				{"2026-04-01", "Mercado", "mercado", "-80,50", ""},
				{"2026-04-02", "Pagamento", "outro", "300,00", ""},
			},
		},
		"digital wallet": {
			"INITIAL_BALANCE;CREDITS;DEBITS;FINAL_BALANCE\n10,00;100,00;-50,00;60,00\n\n" +
				"RELEASE_DATE;TRANSACTION_TYPE;REFERENCE_ID;TRANSACTION_NET_AMOUNT;PARTIAL_BALANCE\n" +
				"01-04-2026;Pix recebido;1;100,00;110,00\n02-04-2026;Pix enviado;2;-50,00;60,00\n",
			[]line{
				{"2026-04-01", "Pix recebido", "outro", "100,00", ""},
				{"2026-04-02", "Pix enviado", "outro", "-50,00", ""},
			},
		},
		"balance that is invested": {
			"data;lançamento;valor\n01/04/2026;PIX;-50,00\n01/04/2026;SALDO APLIC AUT MAIS;30,00\n",
			[]line{{"2026-04-01", "PIX", "outro", "-50,00", ""}},
		},
		"only income, the oldest first": {
			"Data;Descrição;Valor;Saldo\n01/04/2026;Pix A;100,00;150,00\n02/04/2026;Pix B;30,00;180,00\n",
			[]line{
				{"2026-04-01", "Pix A", "outro", "100,00", ""},
				{"2026-04-02", "Pix B", "outro", "30,00", ""},
			},
		},
		"only income, the newest first": {
			"Data;Descrição;Valor;Saldo\n02/04/2026;Pix B;30,00;180,00\n01/04/2026;Pix A;100,00;150,00\n",
			[]line{
				{"2026-04-02", "Pix B", "outro", "30,00", ""},
				{"2026-04-01", "Pix A", "outro", "100,00", ""},
			},
		},
		"one income after the balance of before": {
			"Data;Descrição;Valor;Saldo\n31/03/2026;SALDO ANTERIOR;;50,00\n01/04/2026;Pix;100,00;150,00\n",
			[]line{{"2026-04-01", "Pix", "outro", "100,00", ""}},
		},
		"spending that lowers a balance": {
			"Data;Descrição;Valor;Saldo\n01/04/2026;Pão;10,00;90,00\n02/04/2026;Café;5,00;85,00\n",
			[]line{
				{"2026-04-01", "Pão", "outro", "-10,00", ""},
				{"2026-04-02", "Café", "outro", "-5,00", ""},
			},
		},
		"balance that explains nothing": {
			"Data;Descrição;Valor;Saldo\n01/04/2026;Pão;10,00;\n02/04/2026;Café;5,00;85,00\n",
			[]line{
				{"2026-04-01", "Pão", "outro", "-10,00", ""},
				{"2026-04-02", "Café", "outro", "-5,00", ""},
			},
		},
		"sum with another word": {
			"Data;Descrição;Categoria;Valor\n01/04/2026;Pão;Outro;5,00\n;Soma;;5,00\nTotais;;;5,00\n",
			[]line{{"2026-04-01", "Pão", "outro", "-5,00", ""}},
		},
		"credit and debit": {
			"Extrato de conta corrente\nPeríodo: abril\n\nData;Histórico;Docto.;Crédito (R$);Débito (R$);Saldo (R$)\n" +
				"31/03/2026;SALDO ANTERIOR;;;;100,00\n01/04/2026;PIX RECEBIDO;1;50,00;;150,00\n" +
				"02/04/2026;CONTA DE LUZ;2;0,00;-30,25;119,75\n\nData;Histórico;Docto.;Crédito (R$);Débito (R$);Saldo (R$)\n" +
				"03/04/2026;TARIFA;3;;5,00;114,75\nTotal;;;50,00;35,25;\nOs dados estão sujeitos a alteração\n",
			[]line{
				{"2026-04-01", "PIX RECEBIDO", "outro", "50,00", ""},
				{"2026-04-02", "CONTA DE LUZ", "outro", "-30,25", ""},
				{"2026-04-03", "TARIFA", "outro", "-5,00", ""},
			},
		},
		"lines that moved no money": {
			"Data;Histórico;Valor\n01/04/2026;Tarifa isenta;0,00\n02/04/2026;Mercado;-10,00\n",
			[]line{{"2026-04-02", "Mercado", "outro", "-10,00", ""}},
		},
		"credit and debit that moved no money": {
			"Data;Histórico;Crédito;Débito\n01/04/2026;Tarifa isenta;0,00;0,00\n02/04/2026;Mercado;;10,00\n",
			[]line{{"2026-04-02", "Mercado", "outro", "-10,00", ""}},
		},
		"direction in one letter": {
			"Data;Lançamento;Valor;D/C\n01/04/2026;Compra;10,00;D\n02/04/2026;Depósito;20,00;C\n",
			[]line{
				{"2026-04-01", "Compra", "outro", "-10,00", ""},
				{"2026-04-02", "Depósito", "outro", "20,00", ""},
			},
		},
		"type that is not the direction": {
			"Data;Tipo;Descrição;Valor\n01/04/2026;PIX;Aluguel;-900,00\n02/04/2026;TED;Salário;3.000,00\n",
			[]line{
				{"2026-04-01", "Aluguel", "outro", "-900,00", ""},
				{"2026-04-02", "Salário", "outro", "3.000,00", ""},
			},
		},
		"in English": {
			"Date,Description,Category,Amount\n04/01/2026,Store,Groceries,\"1,234.56\"\n04/15/2026,Bus,Transport,2.50\n",
			[]line{
				{"2026-04-01", "Store", "mercado", "-1.234,56", ""},
				{"2026-04-15", "Bus", "transporte", "-2,50", ""},
			},
		},
		"page named as Excel": {
			"<table><tr><th>Data<th>Descrição<th>Valor<tr><td>01/04/2026<td>Mercado<td>-7,00</table>",
			[]line{{"2026-04-01", "Mercado", "outro", "-7,00", ""}},
		},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			entries, err := sheet.Read([]byte(test.content), fileName, ledger.AllCategories(nil), nil, noSuggestions)
			require.NoError(t, err)
			require.Equal(t, test.want, linesOf(entries))
		})
	}
}

// The file was written by another program, with one sheet for each month.
func TestReadOldExcelWithASheetForEachMonth(t *testing.T) {
	content, err := os.ReadFile("testdata/months.xls")
	require.NoError(t, err)

	entries, err := sheet.Read(content, "months.xls", ledger.AllCategories(nil), nil, noSuggestions)

	require.NoError(t, err)
	require.Equal(t, []line{
		{"2026-01-10", "Aluguel", "moradia", "-1.500,00", ""},
		{"2026-01-11", "Salário", "salario", "4.000,50", ""},
		{"2026-02-10", "Aluguel", "moradia", "-1.500,00", ""},
		{"2026-02-11", "Salário", "salario", "4.000,50", ""},
	}, linesOf(entries))
}

func TestReadTellsWhichSheetHasTheProblem(t *testing.T) {
	content, err := os.ReadFile("testdata/problems.xls")
	require.NoError(t, err)

	_, err = sheet.Read(content, "problems.xls", ledger.AllCategories(nil), nil, noSuggestions)

	require.ErrorContains(t, err, "problems.xls (Fevereiro) line 2: Data")
}

// What a person created wins over what the word usually means.
func TestReadPrefersTheCategoryOfTheOwner(t *testing.T) {
	uber := ledger.Category{ID: category.Custom(uuid.New()), Label: "Uber"}

	entries, err := sheet.Read([]byte("Data;Categoria;Valor\n01/04/2026;uber;1\n02/04/2026;gasolina;2\n"),
		fileName, ledger.AllCategories([]ledger.Category{uber}), nil, noSuggestions)

	require.NoError(t, err)
	require.Equal(t, uber.ID, entries[0].Category)
	require.Equal(t, "transporte", entries[1].Category.String())
}

func TestReadNeverGuessesInSilence(t *testing.T) {
	const header = "Data;Descrição;Categoria;Tipo;Entrada;Saída;Valor\n"
	tests := map[string]struct{ content, problem string }{
		"both columns filled": {"Data;Descrição;Entrada;Saída\n01/04/2026;x;1;2\n", "line 2: Saída"},
		"income with minus":   {header + "01/04/2026;x;Outro;Entrada;;;-1\n", "line 2: Valor"},
		"no known direction":  {"Data;Descrição;Tipo;Valor\n01/04/2026;x;PIX;1\n", "line 2: Tipo"},
		"three decimals":      {header + "01/04/2026;x;Outro;Saída;;;1,005\n", "line 2: Valor"},
		"day that is missing": {header + ";x;Outro;Saída;;;1\n", "line 2: Data"},
		"not really a total":  {header + ";Totalpass;Outro;Saída;;;1\n", "line 2: Data"},
		"not really a sum":    {header + ";Somar;Outro;Saída;;;1\n", "line 2: Data"},
		"no amount":           {header + "01/04/2026;x;Outro;Saída;;;\n", "line 2: Valor"},
		"no header":           {"a;b\n1;2\n", "uma coluna de data"},
		"not a spreadsheet":   {"\x00\x01", "não é uma planilha"},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			_, err := sheet.Read([]byte(test.content), fileName, ledger.AllCategories(nil), nil, noSuggestions)
			require.ErrorIs(t, err, ledger.ErrInvalid)
			require.ErrorContains(t, err, test.problem)
		})
	}
}

// Whatever the file has, an accepted entry follows every rule.
func FuzzReadOnlyReturnsValidEntries(f *testing.F) {
	f.Add("Data;Descrição;Valor\n01/04/2026;x;-1,00\n")
	f.Add("date,title,amount\n2026-04-01,x,1\n")
	f.Add("Data;Entrada;Saída\n01/04/2026;1;\n")
	categories := ledger.AllCategories(nil)
	f.Fuzz(func(t *testing.T, content string) {
		entries, err := sheet.Read([]byte(content), fileName, categories, nil, noSuggestions)
		if err != nil {
			require.ErrorIs(t, err, ledger.ErrInvalid)
			return
		}
		require.NotEmpty(t, entries)
		for index := range entries {
			normalized, err := entries[index].Normalized()
			require.NoError(t, err)
			require.Equal(t, entries[index], *normalized)
		}
	})
}

func BenchmarkRead(b *testing.B) {
	content := []byte("Data;Descrição;Categoria;Tipo;Valor\n" +
		strings.Repeat("15/04/2026;Compra;Mercado;Saída;1.234,56\n", 10_000))
	categories := ledger.AllCategories(nil)
	b.ReportAllocs()
	for b.Loop() {
		if _, err := sheet.Read(content, fileName, categories, nil, noSuggestions); err != nil {
			b.Fatal(err)
		}
	}
}

func linesOf(entries []ledger.Entry) []line {
	lines := make([]line, len(entries))
	for index, entry := range entries {
		amount := entry.Amount
		if entry.Direction == flow.Expense {
			amount = -amount
		}
		lines[index] = line{
			entry.Date.String(), entry.Description, entry.Category.String(),
			strings.Replace(amount.String(), "R$ ", "", 1), entry.Note,
		}
	}
	return lines
}

// Nothing in the file is negative, and still nobody spent the money.
func TestStatementOfABankKeepsTheDirection(t *testing.T) {
	content := "OFXHEADER:100\n<OFX><STMTTRN><DTPOSTED>20260410<TRNAMT>10.50<MEMO>PIX JOANA</STMTTRN></OFX>"

	entries, err := sheet.Read([]byte(content), "banco.ofx", ledger.AllCategories(nil), nil, noSuggestions)

	require.NoError(t, err)
	require.Len(t, entries, 1)
	require.Equal(t, flow.Income, entries[0].Direction)
	require.Equal(t, money.Cents(1050), entries[0].Amount)
	require.Equal(t, "2026-04-10", entries[0].Date.String())
	require.Equal(t, "PIX JOANA", entries[0].Description)
}

// What the bank sums is not an entry, and says nothing about the sign of the others.
func TestTheSignOfASumDoesNotCount(t *testing.T) {
	const purchases = "Data;Descrição;Valor\n10/04/2026;Bar;10,00\n11/04/2026;Feira;5,00\n"
	for name, sum := range map[string]string{
		"without a day": ";Saldo;-15,00\n", "total": ";Total;-15,00\n", "with a day": "11/04/2026;Saldo do dia;-15,00\n",
	} {
		t.Run(name, func(t *testing.T) {
			entries, err := sheet.Read([]byte(purchases+sum), fileName, ledger.AllCategories(nil), nil, noSuggestions)
			require.NoError(t, err)
			require.Len(t, entries, 2)
			require.Equal(t, flow.Expense, entries[0].Direction)
			require.Equal(t, flow.Expense, entries[1].Direction)
		})
	}
}

// Some banks write everything about a payment in one cell.
func TestALongDescriptionGoesToTheNote(t *testing.T) {
	long := strings.Repeat("ç", ledger.MaxDescriptionLength+30)
	read := func(description, note string) ledger.Entry {
		entries, err := sheet.Read([]byte("Data;Descrição;Valor;Obs\n10/04/2026;"+description+";-1;"+note+"\n"),
			fileName, ledger.AllCategories(nil), nil, noSuggestions)
		require.NoError(t, err)
		return entries[0]
	}

	require.Equal(t, strings.Repeat("ç", ledger.MaxDescriptionLength), read(long, "").Description)
	require.Equal(t, long, read(long, "").Note)
	require.Equal(t, "x · "+long, read(long, "x").Note)
	full := strings.Repeat("n", ledger.MaxNoteLength)
	require.Equal(t, full, read(long, full).Note, "what the person wrote comes first")
	require.Empty(t, read(long[:ledger.MaxDescriptionLength], "").Note)
}

// Without a sign in the whole file, only the type tells what went out.
func TestStatementOfABankWithoutSigns(t *testing.T) {
	content := "<OFX><STMTTRN><TRNTYPE>DEBIT<DTPOSTED>20260410<TRNAMT>1.050,10<MEMO>ALUGUEL</STMTTRN></OFX>"

	entries, err := sheet.Read([]byte(content), "banco.ofx", ledger.AllCategories(nil), nil, noSuggestions)

	require.NoError(t, err)
	require.Len(t, entries, 1)
	require.Equal(t, flow.Expense, entries[0].Direction)
	require.Equal(t, money.Cents(105010), entries[0].Amount)
}
