package table

import (
	"fmt"
	"strconv"
	"strings"

	"golang.org/x/net/html"
	"golang.org/x/net/html/atom"
)

// readPage reads the tables of a page. Some banks export one with the name
// ".xls", which Excel opens.
func readPage(text string) ([]Sheet, error) {
	page := pageReader{tokens: html.NewTokenizer(strings.NewReader(text))}
	page.built.open("", false)
	// An error is the end of the text: this reader fails in no other way.
	for kind := page.tokens.Next(); kind != html.ErrorToken; kind = page.tokens.Next() {
		if err := page.take(kind); err != nil {
			return nil, err
		}
	}
	if err := page.endRow(); err != nil {
		return nil, err
	}
	if page.line == 0 {
		return nil, fmt.Errorf("%w: a page without a table", ErrUnreadable)
	}
	return page.built.sheets, nil
}

// pageReader gathers the cells of a page. The end tags are optional in HTML, so
// the start of a cell also ends the previous one.
type pageReader struct {
	tokens   *html.Tokenizer
	built    builder
	line     int
	cells    []Cell
	text     strings.Builder
	isInCell bool
	merged   size // of the cell that is open
	// taken tells, for each column, in how many lines a merged cell still is. It
	// includes the line where the cell starts.
	taken [maxColumns]int
}

// size is how many columns and lines a cell takes.
type size struct {
	columns, lines int
}

func (p *pageReader) take(kind html.TokenType) error {
	switch kind {
	case html.StartTagToken, html.SelfClosingTagToken:
		token := p.tokens.Token()
		return p.start(&token)
	case html.EndTagToken:
		if tag := p.tokens.Token().DataAtom; tag == atom.Td || tag == atom.Th {
			p.endCell()
		}
	case html.TextToken:
		if p.isInCell {
			p.text.Write(p.tokens.Text())
		}
	case html.ErrorToken, html.CommentToken, html.DoctypeToken:
	}
	return nil
}

func (p *pageReader) start(token *html.Token) error {
	switch token.DataAtom { //nolint:exhaustive // only the parts of a table matter
	case atom.Table:
		p.taken = [maxColumns]int{}
	case atom.Tr:
		if err := p.endRow(); err != nil {
			return err
		}
		for column := range p.taken {
			p.taken[column] = max(p.taken[column]-1, 0)
		}
		p.line++
		p.cells = make([]Cell, 0, defaultCellCapacity)
	case atom.Td, atom.Th:
		p.endCell()
		p.isInCell = true
		p.merged = size{columns: span(token, "colspan"), lines: span(token, "rowspan")}
		p.line = max(p.line, 1) // some pages forget to open the first line
	case atom.Br:
		p.text.WriteByte(' ')
	default:
	}
	return nil
}

func (p *pageReader) endRow() error {
	p.endCell()
	if len(p.cells) == 0 {
		return nil
	}
	cells := p.cells
	p.cells = nil
	return p.built.add(p.line, cells)
}

func (p *pageReader) endCell() {
	if p.isInCell {
		p.put(textCell(strings.Join(strings.Fields(p.text.String()), " ")))
	}
	p.text.Reset()
	p.isInCell = false
}

// put places a cell after the ones that come from the lines above, and leaves blank
// the others that it takes.
func (p *pageReader) put(cell Cell) {
	for len(p.cells) < maxColumns && p.taken[len(p.cells)] > 0 {
		p.cells = append(p.cells, Cell{})
	}
	for range min(p.merged.columns, maxColumns-len(p.cells)) {
		p.taken[len(p.cells)] = p.merged.lines
		p.cells = append(p.cells, cell)
		cell = Cell{}
	}
}

// span reads how many columns or lines a cell takes: one, unless it is merged.
func span(token *html.Token, name string) int {
	for _, attribute := range token.Attr {
		if attribute.Key != name {
			continue
		}
		if count, err := strconv.Atoi(strings.TrimSpace(attribute.Val)); err == nil {
			return max(count, 1)
		}
	}
	return 1
}
