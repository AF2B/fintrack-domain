package table

import (
	"fmt"
	"strconv"
	"strings"

	"golang.org/x/net/html"
)

// An OFX file is what a bank exports for a financial program: a list of
// transactions between tags, which the first version of the format never closes.
const (
	statementMark    = "<ofx>"
	transactionStart = "<stmttrn>"
	transactionEnd   = "</stmttrn>"
	listEnd          = "</banktranlist>"

	// postedDigits is the day of "20260410120000[-3:BRT]".
	postedDigits = 8
	// statementHeaderBytes is far above what comes before the mark.
	statementHeaderBytes = 4096
)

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
	return strings.Contains(lowerTags(text[:min(len(text), statementHeaderBytes)]), statementMark)
}

func readStatement(text string) ([]Sheet, error) {
	lower := lowerTags(text)
	var built builder
	built.open("", false)
	if err := built.add(1, statementHeader); err != nil {
		return nil, err
	}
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
		cells, err := transactionCells(text[body:end])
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

func transactionCells(body string) ([]Cell, error) {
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
	column := incomeColumn
	if strings.HasPrefix(amount, "-") {
		column = expenseColumn
	}
	cells := make([]Cell, statementColumns)
	cells[postedColumn] = Cell{Text: posted[:min(len(posted), postedDigits)]}
	cells[nameColumn] = textCell(name)
	cells[column] = Cell{Text: strings.TrimLeft(amount, "+-"), IsNumber: true}
	return cells, nil
}

// statementAmount writes the amount with ".", since some banks use the comma. The
// format has no thousands.
func statementAmount(text string) (string, error) {
	amount := strings.Replace(strings.TrimSpace(text), ",", ".", 1)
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
		if end := strings.IndexAny(value, "<\r\n"); end >= 0 {
			value = value[:end]
		}
		return strings.TrimSpace(html.UnescapeString(value))
	}
	return ""
}
