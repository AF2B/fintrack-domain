package table

import (
	"fmt"
	"regexp"
	"strconv"
	"strings"

	"golang.org/x/net/html"
)

// An OFX file is what a bank exports for a financial program: a list of
// transactions between tags, which the first version of the format never closes.
const (
	statementMark    = "<ofx"
	transactionStart = "<stmttrn>"
	transactionEnd   = "</stmttrn>"
	listEnd          = "</banktranlist>"
	amountStart      = "<trnamt>"
	literalStart     = "<![CDATA["
	literalEnd       = "]]>"

	minus = "-"

	// unnamed describes a transaction whose name the bank left out.
	unnamed = "Sem descrição"

	// postedDigits is the day of "20260410120000[-3:BRT]".
	postedDigits = 8
	// statementHeaderBytes is far above what comes before the mark.
	statementHeaderBytes = 4096
)

// debitTypes are the types of a transaction that take money out, by the
// specification of the format.
var debitTypes = map[string]bool{
	"DEBIT": true, "PAYMENT": true, "CHECK": true, "ATM": true, "POS": true, "CASH": true,
	"FEE": true, "SRVCHG": true, "DIRECTDEBIT": true, "REPEATPMT": true,
}

// entity is a character written as "&amp;". HTML also accepts some without the
// semicolon, but there the text is of a bank that did not escape it: "B&REG LTDA".
var entity = regexp.MustCompile(`&#?[0-9A-Za-z]+;`)

// Columns of the sheet that a statement becomes. The two last ones keep the
// direction, which the file tells by the sign.
const (
	postedColumn = iota
	nameColumn
	incomeColumn
	expenseColumn
	statementColumns
)

// statementHeader names the columns as a person would.
var statementHeader = []Cell{
	postedColumn:  {Text: "Data"},
	nameColumn:    {Text: "Descrição"},
	incomeColumn:  {Text: "Entrada"},
	expenseColumn: {Text: "Saída"},
}

// isStatement tells whether a text is an OFX file.
func isStatement(text string) bool {
	_, rest, found := strings.Cut(lowerTags(text[:min(len(text), statementHeaderBytes)]), statementMark)
	return found && rest != "" && strings.ContainsRune("> \t\r\n", rune(rest[0])) // the root may have attributes
}

func readStatement(text string) ([]Sheet, error) {
	lower := lowerTags(text)
	var built builder
	built.open("", false)
	if err := built.add(1, statementHeader); err != nil {
		return nil, err
	}
	hasSigns := hasNegativeAmount(lower)
	line, position, last := 1, 0, 1
	for {
		start := strings.Index(lower[position:], transactionStart)
		if start < 0 {
			return built.sheets, nil
		}
		start += position
		line += strings.Count(lower[position:start], "\n")
		body := start + len(transactionStart)
		end := body + transactionLength(lower[body:])
		cells, err := transactionCells(text[body:end], hasSigns)
		if err != nil {
			return nil, fmt.Errorf("line %d: %w", line, err)
		}
		last = max(line, last+1) // some files have everything in one line
		if err := built.add(last, cells); err != nil {
			return nil, err
		}
		line += strings.Count(lower[start:end], "\n")
		position = end
	}
}

// lowerTags changes only the letters of the tags, and never the size of the text:
// a position in one is the same in the other.
func lowerTags(text string) string {
	lower := []byte(text)
	for index, letter := range lower {
		if 'A' <= letter && letter <= 'Z' {
			lower[index] = letter - 'A' + 'a'
		}
	}
	return string(lower)
}

// transactionLength returns where the first of the marks that end a transaction
// is: some banks forget the right one.
func transactionLength(lower string) int {
	length := len(lower)
	for _, mark := range [...]string{transactionEnd, transactionStart, listEnd} {
		if found := strings.Index(lower[:length], mark); found >= 0 {
			length = found
		}
	}
	return length
}

// hasNegativeAmount tells whether the file follows the format, where what goes out
// is negative.
func hasNegativeAmount(lower string) bool {
	for part := range strings.SplitSeq(lower, amountStart) {
		if strings.HasPrefix(strings.TrimSpace(part), minus) {
			return true
		}
	}
	return false
}

// transactionCells reads one transaction.
//
// Parameters:
//   - body: what is between the tags of the transaction
//   - hasSigns: whether the file tells the direction by the sign; without any, the
//     type of the transaction tells it
func transactionCells(body string, hasSigns bool) ([]Cell, error) {
	posted := tagValue(body, "DTPOSTED")
	amount, err := statementAmount(tagValue(body, "TRNAMT"))
	if err != nil {
		return nil, err
	}
	name, memo := tagValue(body, "NAME"), tagValue(body, "MEMO")
	switch {
	case name == "" || strings.Contains(memo, name):
		name = memo
	case memo != "" && !strings.Contains(name, memo):
		name += " " + memo
	}
	if name == "" {
		name = unnamed
	}
	column := incomeColumn
	isDebit := !hasSigns && debitTypes[strings.ToUpper(tagValue(body, "TRNTYPE"))]
	if isDebit || strings.HasPrefix(amount, minus) {
		column = expenseColumn
	}
	cells := make([]Cell, statementColumns)
	cells[postedColumn] = Cell{Text: posted[:min(len(posted), postedDigits)]}
	cells[nameColumn] = textCell(name)
	cells[column] = Cell{Text: strings.TrimLeft(amount, "+-"), IsNumber: true}
	return cells, nil
}

// statementAmount writes the amount with ".", since some banks use the comma. The
// format has no thousands, but some banks write them: with both separators, the
// last one is of the cents.
func statementAmount(text string) (string, error) {
	amount := strings.Join(strings.Fields(text), "") // "- 10.00"
	switch dot, comma := strings.LastIndexByte(amount, '.'), strings.LastIndexByte(amount, ','); {
	case dot >= 0 && comma > dot:
		amount = strings.ReplaceAll(amount, ".", "")
	case comma >= 0 && dot > comma:
		amount = strings.ReplaceAll(amount, ",", "")
	}
	amount = strings.Replace(amount, ",", ".", 1)
	if _, err := strconv.ParseFloat(amount, 64); err != nil {
		return "", fmt.Errorf("%w: a transaction without an amount", ErrUnreadable)
	}
	return amount, nil
}

// tagValue returns what comes after a tag, up to the next one or the end of the
// line.
func tagValue(body, tag string) string {
	mark := "<" + tag + ">"
	for start := 0; start+len(mark) <= len(body); start++ {
		if body[start] != '<' || !strings.EqualFold(body[start:start+len(mark)], mark) {
			continue
		}
		value := body[start+len(mark):]
		if literal, isLiteral := strings.CutPrefix(strings.TrimSpace(value), literalStart); isLiteral {
			literal, _, _ = strings.Cut(literal, literalEnd)
			return strings.TrimSpace(literal)
		}
		if end := strings.IndexAny(value, "<\r\n"); end >= 0 {
			value = value[:end]
		}
		return strings.TrimSpace(entity.ReplaceAllStringFunc(value, html.UnescapeString))
	}
	return ""
}
