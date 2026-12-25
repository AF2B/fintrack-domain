package table

import (
	"fmt"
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
}

func (p *pageReader) take(kind html.TokenType) error {
	switch kind {
	case html.StartTagToken, html.SelfClosingTagToken:
		return p.start(p.tokens.Token().DataAtom)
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

func (p *pageReader) start(tag atom.Atom) error {
	switch tag { //nolint:exhaustive // only the parts of a table matter
	case atom.Tr:
		if err := p.endRow(); err != nil {
			return err
		}
		p.line++
		p.cells = make([]Cell, 0, defaultCellCapacity)
	case atom.Td, atom.Th:
		p.endCell()
		p.isInCell = true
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
	if p.isInCell && len(p.cells) < maxColumns {
		text := html.UnescapeString(p.text.String())
		p.cells = append(p.cells, textCell(strings.Join(strings.Fields(text), " ")))
	}
	p.text.Reset()
	p.isInCell = false
}
