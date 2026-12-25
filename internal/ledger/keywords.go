package ledger

import "github.com/AF2B/fintrack-domain/category"

// The keywords tell what a description is usually about, in the words of
// [merchantOf]. Only what leaves no doubt is here: a wrong category is worse than
// none.
var (
	expenseKeywords = keywordsOf(map[string][]string{
		// A store that sells everything says nothing about what was bought.
		"outro":   {"mercado livre", "mercado pago"},
		"moradia": {"aluguel", "condominio", "imobiliaria"},
		"contas": {
			"conta de agua", "conta de luz", "conta de gas", "energia eletrica", "enel", "cemig", "copel",
			"sabesp", "copasa", "comgas", "saneamento", "internet", "telefonica", "vivo", "claro", "tim",
		},
		"mercado": {
			"mercado", "supermercado", "supermercados", "hipermercado", "mercadinho", "hortifruti",
			"sacolao", "acougue", "atacadao", "assai", "carrefour", "pao de acucar",
		},
		"alimentacao": {
			"uber eats", "ifood", "restaurante", "lanchonete", "padaria", "panificadora", "pizzaria",
			"hamburgueria", "churrascaria", "cafeteria", "sorveteria", "mcdonalds", "burger king",
		},
		"transporte": {
			"uber", "cabify", "taxi", "combustivel", "gasolina", "posto", "ipiranga", "estacionamento",
			"pedagio", "sem parar", "veloe", "metro", "onibus", "bilhete unico", "oficina",
		},
		"saude": {
			"farmacia", "drogaria", "drogasil", "droga raia", "hospital", "clinica", "laboratorio",
			"dentista", "odontologia", "psicologo", "psicologa", "plano de saude", "posto de saude",
		},
		"educacao":  {"escola", "faculdade", "universidade", "colegio", "curso", "livraria", "udemy", "alura"},
		"filhos":    {"creche", "bercario", "brinquedo", "brinquedos", "fralda", "fraldas"},
		"pets":      {"petshop", "pet shop", "petz", "cobasi", "veterinario", "veterinaria", "clinica veterinaria"},
		"vestuario": {"renner", "riachuelo", "calcados", "roupa", "roupas", "sapataria"},
		"beleza":    {"cabeleireiro", "cabeleireira", "barbearia", "barbeiro", "manicure", "salao de beleza", "perfumaria"},
		"lazer":     {"cinema", "cinemark", "teatro", "ingresso", "ingressos", "steam", "playstation"},
		"assinatura": {
			"netflix", "spotify", "amazon prime", "disney", "globoplay", "deezer", "youtube premium",
			"google one", "icloud", "assinatura",
		},
		"viagem":        {"hotel", "pousada", "airbnb", "booking", "decolar", "passagem aerea"},
		"impostos":      {"imposto", "iptu", "ipva", "irpf", "darf", "licenciamento"},
		"seguros":       {"seguro", "seguradora"},
		"dividas":       {"emprestimo", "financiamento"},
		"investimentos": {"investimento", "investimentos", "cdb", "tesouro direto", "corretora"},
	})

	incomeKeywords = keywordsOf(map[string][]string{
		"salario":     {"salario", "folha de pagamento", "pro labore", "decimo terceiro"},
		"renda-extra": {"freelance", "freela", "rendimento", "rendimentos", "dividendo", "dividendos"},
	})
)

// keywordsOf turns the lists above, which are easy to read, into a search by
// keyword. A code that is not a category is left out, and a test refuses it.
func keywordsOf(lists map[string][]string) map[string]category.ID {
	count := 0
	for _, words := range lists {
		count += len(words)
	}
	keywords := make(map[string]category.ID, count)
	for code, words := range lists {
		id, err := category.Parse(code)
		if err != nil {
			continue
		}
		for _, word := range words {
			keywords[word] = id
		}
	}
	return keywords
}
