package sheet

import (
	"strings"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/table"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// column is what a column of a file is for.
type column uint8

// Every column that is understood.
const (
	dateColumn column = iota
	descriptionColumn
	categoryColumn
	directionColumn
	amountColumn
	creditColumn
	debitColumn
	noteColumn
	balanceColumn
	columnCount
)

// columnNames gives the names that people and banks use for each column, as
// [table.Fold] writes them. When a file has two for the same column, the one that
// comes first here wins.
var columnNames = [columnCount][]string{
	dateColumn: {
		"data", "date", "dia", "dt", "data lancamento", "data do lancamento", "data de lancamento",
		"data mov", "data movimento", "data movimentacao", "data da movimentacao", "data do movimento",
		"data transacao", "data da transacao", "data compra", "data da compra", "data de compra", "data operacao",
		"data da operacao", "data pagamento", "data do pagamento", "data de pagamento", "data hora",
		"data e hora", "transaction date", "posted date", "vencimento", "data vencimento", "data de vencimento",
		"release date",
	},
	descriptionColumn: {
		"descricao", "description", "title", "titulo", "historico", "lancamento", "lancamentos",
		"estabelecimento", "nome", "item", "memo", "detalhes", "detalhe", "movimentacao", "transacao",
		"favorecido", "merchant", "payee", "name", "referencia", "transaction type",
	},
	categoryColumn: {
		"categoria", "category", "categorias", "grupo", "classificacao", "categoria da despesa",
		"categoria de despesa", "tipo de gasto", "tipo de despesa",
	},
	directionColumn: {
		"tipo", "type", "natureza", "entrada saida", "entrada ou saida", "receita despesa", "d c", "c d",
		"dc", "debito credito", "credito debito", "tipo de lancamento", "tipo lancamento",
		"tipo de movimento", "tipo de transacao", "operacao",
	},
	amountColumn: {
		"valor", "amount", "value", "valor r", "valor em r", "valor em reais", "valor brl", "valor total",
		"valor final", "valor pago", "valor da compra", "valor da transacao", "quantia", "montante", "total",
		"preco", "price", "transaction net amount",
	},
	creditColumn: {
		"entrada", "entradas", "credito", "creditos", "receita", "receitas", "valor credito",
		"valor entrada", "valor de entrada", "deposito", "depositos", "credit", "income",
	},
	debitColumn: {
		"saida", "saidas", "debito", "debitos", "despesa", "despesas", "gasto", "gastos", "valor debito",
		"valor saida", "valor de saida", "retirada", "retiradas", "debit", "expense",
	},
	noteColumn: {
		"notas", "nota", "observacao", "observacoes", "obs", "anotacao", "anotacoes", "comentario",
		"comentarios", "note", "notes",
	},
	balanceColumn: {"saldo", "saldo do dia", "saldo dia", "saldo apos lancamento", "saldo atual", "balance"},
}

// directionWords tells the direction of what people write in a cell.
var directionWords = wordsOf(map[flow.Direction][]string{
	flow.Income: {
		"entrada", "entradas", "receita", "receitas", "credito", "credit", "c", "e", "r", "income",
		"ganho", "recebimento", "recebido", "deposito", "in",
	},
	flow.Expense: {
		"saida", "saidas", "despesa", "despesas", "debito", "debit", "d", "s", "expense", "gasto",
		"gastos", "pagamento", "pago", "compra", "out",
	},
})

// categoryWords gives the built-in category of what other programs and people
// call it.
var categoryWords = wordsOf(map[string][]string{
	"moradia":     {"casa", "aluguel", "condominio", "habitacao", "rent", "housing"},
	"contas":      {"contas", "conta", "luz", "agua", "gas", "energia", "internet", "telefone", "celular", "utilities"},
	"mercado":     {"supermercado", "supermercados", "feira", "hortifruti", "groceries"},
	"alimentacao": {"comida", "restaurante", "restaurantes", "lanche", "refeicao", "delivery", "food"},
	"transporte":  {"transportes", "combustivel", "gasolina", "uber", "carro", "veiculo", "estacionamento", "transport"},
	"saude":       {"farmacia", "medico", "remedio", "remedios", "plano de saude", "academia", "health"},
	"educacao":    {"escola", "faculdade", "curso", "cursos", "livros", "education"},
	"filhos":      {"filho", "crianca", "criancas", "kids"},
	"pets":        {"pet", "animais", "veterinario"},
	"vestuario":   {"roupa", "roupas", "calcados", "clothing"},
	"beleza":      {"beleza e cuidados", "cuidados pessoais", "salao", "barbearia", "cosmeticos"},
	"lazer":       {"entretenimento", "diversao", "cinema", "entertainment", "leisure"},
	"assinatura":  {"assinaturas", "streaming", "subscriptions"},
	"viagem":      {"viagens", "hotel", "passagens", "travel"},
	"presentes":   {"presente", "doacao", "doacoes", "presentes e doacoes", "gifts"},
	"impostos":    {"imposto", "taxas", "tarifas", "tributos", "iof", "impostos e taxas", "taxes"},
	"seguros":     {"seguro", "insurance"},
	"dividas":     {"divida", "emprestimo", "emprestimos", "financiamento", "juros", "dividas e emprestimos"},
	"investimentos": {
		"investimento", "poupanca", "aplicacao", "aplicacoes", "investments",
	},
	"salario":     {"salarios", "ordenado", "13 salario", "decimo terceiro", "salary"},
	"renda-extra": {"freelance", "freela", "bonus", "comissao", "outras receitas", "rendimento", "rendimentos"},
	"outro":       {"outros", "outra", "outras", "diversos", "geral", "other", "others"},
})

// balanceWords are the lines of a statement that are not entries.
var balanceWords = wordsOf(map[bool][]string{true: {
	"saldo", "saldo anterior", "saldo inicial", "saldo final", "saldo atual", "saldo do dia", "saldo dia",
	"saldo parcial", "saldo em conta", "saldo disponivel", "saldo bloqueado", "saldo total",
	"saldo total disponivel dia", "saldo aplic aut mais", "saldo da conta", "s a l d o",
}})

// totalWords begin the line that sums the others.
var totalWords = [...]string{"total", "totais", "soma"}

// wordsOf turns the lists above, which are easy to read, into a search by word.
func wordsOf[T comparable](lists map[T][]string) map[string]T {
	count := 0
	for _, words := range lists {
		count += len(words)
	}
	meanings := make(map[string]T, count)
	for meaning, words := range lists {
		for _, word := range words {
			meanings[word] = meaning
		}
	}
	return meanings
}

// categoryFinder finds the category that a cell names.
type categoryFinder struct {
	byName map[string]ledger.Category
	byID   map[string]ledger.Category
}

func newCategoryFinder(categories []ledger.Category) categoryFinder {
	finder := categoryFinder{
		byName: make(map[string]ledger.Category, len(categories)),
		byID:   make(map[string]ledger.Category, len(categories)),
	}
	for _, known := range categories {
		finder.byID[known.ID.String()] = known
		name := categoryKey(known.Label)
		// A removed category gives way to a current one with the same name.
		if _, taken := finder.byName[name]; !taken || !known.Removed {
			finder.byName[name] = known
		}
	}
	return finder
}

// find looks for the exact name first: what the person created wins over what a
// word usually means.
func (f *categoryFinder) find(name string) (ledger.Category, bool) {
	if found, exists := f.byName[categoryKey(name)]; exists {
		return found, true
	}
	if found, exists := f.byID[strings.ToLower(name)]; exists {
		return found, true
	}
	found, exists := f.byID[categoryWords[table.Fold(name)]]
	return found, exists
}

func (f *categoryFinder) other() ledger.Category { return f.byID[category.Other.String()] }

// categoryKey keeps a name that has only symbols, such as an emoji.
func categoryKey(label string) string {
	if folded := table.Fold(label); folded != "" {
		return folded
	}
	return strings.TrimSpace(label)
}
