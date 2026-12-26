package table_test

import (
	"bytes"
	"encoding/binary"
	"fmt"
	"os"
	"slices"
	"strings"
	"testing"
	"unicode/utf16"

	"github.com/stretchr/testify/require"
	"github.com/xuri/excelize/v2"

	"github.com/AF2B/fintrack-domain/money"
	"github.com/AF2B/fintrack-domain/table"
)

// The files .xls of testdata were written by another program (xlwt), with
// synthetic data.
func TestOldWorkbook(t *testing.T) {
	const entries = 700
	sheets := read(t, file(t, "entries.xls"))

	require.Len(t, sheets, 2, "the hidden sheet stays out")
	require.Equal(t, "Lançamentos", sheets[0].Name)
	rows := sheets[0].Rows
	require.True(t, len(rows) == entries+3, "title, header, entries and formulas")
	require.Equal(t, 3, rows[1].Number)
	require.Equal(t, []string{"Data", "Descrição", "Categoria", "Tipo", "Valor", "Notas"}, texts(rows[1]))

	dates, amounts := sheets[0].DatesOf(0), sheets[0].AmountsOf(4)
	want := []money.Cents{1234, 123400, 150000055, 10}
	for index := range entries {
		row := &rows[index+2]
		repeated := "ção"
		if index%3 == 0 {
			repeated = "Привет €"
		}
		require.Equal(t,
			strings.TrimSpace(fmt.Sprintf("Compra número %d %s", index, strings.Repeat(repeated, 1+index%9))),
			row.Cell(1).Text)
		date, valid := dates.Parse(row.Cell(0))
		require.True(t, valid)
		require.Equal(t, fmt.Sprintf("2026-04-%02d", index%30+1), date.String())
		amount, valid := amounts.Parse(row.Cell(4))
		require.True(t, valid)
		require.Equal(t, want[index%len(want)], amount)
	}
	formulas := rows[len(rows)-1]
	require.Equal(t, []string{"", "Total", "", "", "12.5"}, texts(formulas))
}

func TestOldWorkbookCountsFrom1904(t *testing.T) {
	sheet := read(t, file(t, "from1904.xls"))[0]

	date, valid := sheet.DatesOf(0).Parse(sheet.Rows[2].Cell(0))

	require.True(t, valid)
	require.Equal(t, "2026-04-01", date.String())
}

// Formulas that are alike keep one text: it comes between a cell and its result.
func TestOldWorkbookSharedFormulas(t *testing.T) {
	const (
		start, end, sheet, formula, result   = 0x0809, 0x000A, 0x0085, 0x0006, 0x0207
		sharedFormula, arrayFormula, dataOps = 0x04BC, 0x0221, 0x0236
	)
	record := func(kind uint16, body ...byte) []byte {
		header := binary.LittleEndian.AppendUint16(nil, kind)
		return append(binary.LittleEndian.AppendUint16(header, uint16(len(body))), body...)
	}
	text := func(line byte, value string, between uint16) []byte {
		cell := record(formula, line, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xFF, 0xFF, 0, 0, 0, 0, 0, 0)
		cell = append(cell, record(between, make([]byte, 10)...)...)
		return append(cell, record(result, append([]byte{byte(len(value)), 0, 0}, value...)...)...)
	}
	stream := make([]byte, 0, 256)
	stream = append(stream, record(start, 0, 6, 5, 0)...)
	sheetStart := byte(len(stream) + 4 + 9 + 4)
	stream = append(stream, record(sheet, sheetStart, 0, 0, 0, 0, 0, 1, 0, 'a')...)
	stream = append(stream, record(end)...)
	stream = append(stream, record(start, 0, 6, 0x10, 0)...)
	stream = append(stream, text(0, "Mercado", sharedFormula)...)
	stream = append(stream, text(1, "Feira", arrayFormula)...)
	stream = append(stream, text(2, "Loja", dataOps)...)
	stream = append(stream, record(end)...)

	rows := read(t, compound(stream))[0].Rows

	require.Len(t, rows, 3)
	for index, want := range []string{"Mercado", "Feira", "Loja"} {
		require.Equal(t, []string{want}, texts(rows[index]))
	}
}

func TestWorkbook(t *testing.T) {
	workbook := excelize.NewFile()
	require.NoError(t, workbook.SetSheetRow("Sheet1", "A2", &[]any{"1.234", 1.234, 1234.5, "  texto\u00a0"}))
	_, err := workbook.NewSheet("Oculta")
	require.NoError(t, err)
	require.NoError(t, workbook.SetSheetVisible("Oculta", false))
	content, err := workbook.WriteToBuffer()
	require.NoError(t, err)

	sheets := read(t, content.Bytes())

	require.Len(t, sheets, 1)
	require.Equal(t, []table.Row{{Number: 2, Cells: []table.Cell{
		{Text: "1.234"}, {Text: "1.234", IsNumber: true}, {Text: "1234.5", IsNumber: true}, {Text: "texto"},
	}}}, sheets[0].Rows)
}

// Only the type of the cell tells a thousand from a little more than one, on the
// first line and on the last.
func TestLongWorkbookKeepsTheTypeOfEveryCell(t *testing.T) {
	const lines = 1_500
	workbook := excelize.NewFile()
	for line := 1; line <= lines; line++ {
		require.NoError(t, workbook.SetCellStr("Sheet1", fmt.Sprintf("A%d", line), "1.500"))
	}
	content, err := workbook.WriteToBuffer()
	require.NoError(t, err)

	sheet := read(t, content.Bytes())[0]

	require.Len(t, sheet.Rows, lines)
	amounts := sheet.AmountsOf(0)
	for _, row := range sheet.Rows {
		amount, valid := amounts.Parse(row.Cell(0))
		require.True(t, valid)
		require.Equal(t, money.Cents(150_000), amount, "line %d", row.Number)
	}
}

// The library writes no result of a formula, so the file is made by hand.
func TestWorkbookFormulas(t *testing.T) {
	const relations = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
	const main = "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
	content := zipped(t, map[string]string{
		"[Content_Types].xml": `<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">` +
			`<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>` +
			`<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>` +
			`<Override PartName="/xl/sheet.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/></Types>`,
		"_rels/.rels": `<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">` +
			`<Relationship Id="r1" Type="` + relations + `/officeDocument" Target="xl/workbook.xml"/></Relationships>`,
		"xl/_rels/workbook.xml.rels": `<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">` +
			`<Relationship Id="r1" Type="` + relations + `/worksheet" Target="sheet.xml"/></Relationships>`,
		"xl/workbook.xml": `<workbook xmlns="` + main + `" xmlns:r="` + relations + `"><sheets><sheet name="a" sheetId="1" r:id="r1"/></sheets></workbook>`,
		"xl/sheet.xml": `<worksheet xmlns="` + main + `"><sheetData><row r="1">` +
			`<c r="A1" t="str"><f>TEXT(1500,"#.##0")</f><v>1.500</v></c><c r="B1"><f>3/2</f><v>1.500</v></c></row></sheetData></worksheet>`,
	})

	rows := read(t, content)[0].Rows

	require.Equal(t, []table.Cell{{Text: "1.500"}, {Text: "1.500", IsNumber: true}}, rows[0].Cells)
}

func TestSeparatedTexts(t *testing.T) {
	want := [][]string{{"Data", "Descrição", "Valor"}, {"15/04/2026", "Pão, café", "10,50"}}
	windows := strings.NewReplacer("ç", "\xe7", "ã", "\xe3", "é", "\xe9")
	const semicolons = "Data;Descrição;Valor\n15/04/2026;Pão, café;10,50\n"
	tests := map[string]string{
		"semicolon":     semicolons,
		"comma":         "Data,Descrição,Valor\r\n15/04/2026,\"Pão, café\",\"10,50\"\r\n",
		"comma, space":  "\"Data\", \"Descrição\", \"Valor\"\n15/04/2026, \"Pão, café\", \"10,50\"\n",
		"tab":           "Data\tDescrição\tValor\n15/04/2026\tPão, café\t10,50",
		"bar":           "Data|Descrição|Valor\n15/04/2026|Pão, café|10,50",
		"named by hint": "sep=;\r\n" + semicolons,
		"old Mac":       strings.ReplaceAll(semicolons, "\n", "\r"),
		"mark of UTF-8": "\xef\xbb\xbf" + semicolons,
		"Windows":       windows.Replace(semicolons),
		"UTF-16":        "\xff\xfe" + utf16Text(semicolons),
	}
	for name, content := range tests {
		t.Run(name, func(t *testing.T) {
			rows := read(t, []byte(content))[0].Rows
			require.Len(t, rows, len(want))
			for index := range rows {
				require.Equal(t, want[index], texts(rows[index]))
			}
		})
	}
}

// The line of a problem must be the one that the person sees.
func TestTextKeepsTheNumberOfTheLine(t *testing.T) {
	rows := read(t, []byte("sep=;\nBanco Exemplo\n\nData;Valor\n;\n1;2\n"))[0].Rows

	numbers := make([]int, len(rows))
	for index := range rows {
		numbers[index] = rows[index].Number
	}
	require.Equal(t, []int{2, 4, 6}, numbers)
}

// A quote that never closes is a letter: it must not take the next lines with it.
func TestUnclosedQuotes(t *testing.T) {
	tests := map[string]struct {
		content string
		want    [][]string
	}{
		"until the end": {
			"a;\"Loja;1\nb;Bar;2\nc;Feira;3\n",
			[][]string{{"a", "\"Loja", "1"}, {"b", "Bar", "2"}, {"c", "Feira", "3"}},
		},
		"until another quote": {
			"a;\"Loja\r\nb;\"Bar; x\";2\r\n",
			[][]string{{"a", "\"Loja"}, {"b", "Bar; x", "2"}},
		},
		"in the last line":         {"a;1\nb;\"Loja;2", [][]string{{"a", "1"}, {"b", "\"Loja", "2"}}},
		"a line break that closes": {"a;\"x\ny\";1\nb;\"\"\"z\"\"\";2\n", [][]string{{"a", "x\ny", "1"}, {"b", "\"z\"", "2"}}},
		"quotes inside a cell":     {"a;\"x \"y\" z\";1\nb;x\"y;2\n", [][]string{{"a", "x \"y\" z", "1"}, {"b", "x\"y", "2"}}},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			rows := read(t, []byte(test.content))[0].Rows
			found := make([][]string, 0, len(rows))
			for _, row := range rows {
				found = append(found, texts(row))
			}
			require.Equal(t, test.want, found)
		})
	}
}

func TestPage(t *testing.T) {
	const page = `<html><head><style>td{color:red}</style></head><body><table>
<tr><th>Data<th>Descri&ccedil;&atilde;o<th>Valor</tr>
<tr><td>15/04/2026</td><td><b>P&atilde;o</b><br>caf&eacute;</td><td>&nbsp;10,50</td></tr></table>`

	rows := read(t, []byte(page))[0].Rows

	require.Len(t, rows, 2)
	require.Equal(t, []string{"Data", "Descrição", "Valor"}, texts(rows[0]))
	require.Equal(t, []string{"15/04/2026", "Pão café", "10,50"}, texts(rows[1]))
}

// A merged cell takes the place of others, which come blank, as in Excel.
func TestPageWithMergedCells(t *testing.T) {
	const page = `<table>
<tr><td colspan="2">Extrato</td><td>x</td></tr>
<tr><td rowspan="3">10/04/2026</td><td>Bar</td><td>1</td></tr>
<tr><td>Feira</td><td rowspan=2 colspan=2>2</td><td>a</td></tr>
<tr><td>Loja</td><td>b</td></tr>
<tr><td>11/04/2026</td><td>Café</td><td>3</td></tr></table>
<table><tr><td rowspan="9">c</td></tr></table><table><tr><td colspan="0" rowspan="x">d</td><td>e</td></tr></table>`

	rows := read(t, []byte(page))[0].Rows

	found := make([][]string, 0, len(rows))
	for _, row := range rows {
		found = append(found, texts(row))
	}
	require.Equal(t, [][]string{
		{"Extrato", "", "x"},
		{"10/04/2026", "Bar", "1"},
		{"", "Feira", "2", "", "a"},
		{"", "Loja", "", "", "b"},
		{"11/04/2026", "Café", "3"},
		{"c"},
		{"d", "e"},
	}, found)
}

// The text of an entity is not an entity of its own.
func TestPageDecodesTheTextOnce(t *testing.T) {
	rows := read(t, []byte("<table><tr><td>B&amp;REG LTDA<td>A&amp;amp;B<td>A &amp; B</table>"))[0].Rows

	require.Equal(t, []string{"B&REG LTDA", "A&amp;B", "A & B"}, texts(rows[0]))
}

func TestReadRefuses(t *testing.T) {
	long := strings.Repeat("a;b\n", table.MaxRows+1)
	tests := map[string]struct {
		content []byte
		want    error
	}{
		"page without table": {[]byte("<html><p>x</p></html>"), table.ErrUnreadable},
		"binary":             {[]byte("a\x00b"), table.ErrUnreadable},
		"broken workbook":    {[]byte("PK\x03\x04 broken"), table.ErrUnreadable},
		"broken old":         {[]byte("\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1 broken"), table.ErrUnreadable},
		"protected":          {protected(t), table.ErrProtected},
		"too long":           {[]byte(long), table.ErrTooLong},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			_, err := table.Read(test.content)
			require.ErrorIs(t, err, test.want)
		})
	}
}

func FuzzRead(f *testing.F) {
	// The small file: one with hundreds of lines makes the search too slow.
	content, err := os.ReadFile("testdata/from1904.xls")
	require.NoError(f, err)
	f.Add(content)
	f.Add([]byte("Data;Valor\n1;2"))
	f.Add([]byte("<table><tr><td>x"))
	f.Add([]byte("<OFX><STMTTRN><DTPOSTED>20260410<TRNAMT>-1,5<NAME>x<MEMO>y</STMTTRN><STMTTRN><TRNAMT>1"))
	f.Fuzz(checkSheets)
}

// The compressed file would hide the text from the search.
func FuzzReadDocument(f *testing.F) {
	f.Add(`<style name="h"><table-properties display="false"/></style><table style-name="h"/>` +
		`<table name="a"><table-row number-rows-repeated="2"><table-cell value-type="float" value="1.5">` +
		`<annotation><p>n</p></annotation><p>1<s/>5</p></table-cell><table-cell number-columns-repeated="3"/></table-row></table>`)
	f.Fuzz(func(t *testing.T, content string) {
		checkSheets(t, zipped(t, map[string]string{"content.xml": content}))
	})
}

// checkSheets reads a file, whatever is in it, and checks what never changes.
func checkSheets(t *testing.T, content []byte) {
	sheets, err := table.Read(content)
	if err != nil {
		return
	}
	for index := range sheets {
		last := 0
		for _, row := range sheets[index].Rows {
			require.Greater(t, row.Number, last, "lines in order")
			require.NotEmpty(t, row.Cells)
			last = row.Number
		}
	}
}

func BenchmarkReadText(b *testing.B) {
	content := []byte("Data;Descrição;Valor\n" + strings.Repeat("15/04/2026;Mercado;1.234,56\n", 10_000))
	b.ReportAllocs()
	for b.Loop() {
		if _, err := table.Read(content); err != nil {
			b.Fatal(err)
		}
	}
}

func read(t *testing.T, content []byte) []table.Sheet {
	t.Helper()
	sheets, err := table.Read(content)
	require.NoError(t, err)
	return sheets
}

func file(t *testing.T, name string) []byte {
	t.Helper()
	content, err := os.ReadFile("testdata/" + name)
	require.NoError(t, err)
	return content
}

func protected(t *testing.T) []byte {
	t.Helper()
	var content bytes.Buffer
	require.NoError(t, excelize.NewFile().Write(&content, excelize.Options{Password: "test"}))
	return content.Bytes()
}

func texts(row table.Row) []string {
	values := make([]string, len(row.Cells))
	for index, cell := range row.Cells {
		values[index] = cell.Text
	}
	return values
}

func utf16Text(text string) string {
	units := utf16.Encode([]rune(text))
	content := make([]byte, 0, 2*len(units))
	for _, unit := range units {
		content = binary.LittleEndian.AppendUint16(content, unit)
	}
	return string(content)
}

// compound puts a stream in the container of an old Excel file, with one sector for
// the table of sectors and another for the directory.
func compound(stream []byte) []byte {
	const (
		sector, shortest       = 512, 4096
		free, last, tableMark  = 0xFFFFFFFF, 0xFFFFFFFE, 0xFFFFFFFD
		entrySize, firstSector = 128, 2
	)
	stream = append(stream, make([]byte, shortest)...)
	stream = stream[:len(stream)/sector*sector]
	order := binary.LittleEndian

	header := make([]byte, sector)
	copy(header, "\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1")
	for offset, value := range map[int]uint16{24: 0x3E, 26: 3, 28: 0xFFFE, 30: 9, 32: 6} {
		order.PutUint16(header[offset:], value)
	}
	for offset, value := range map[int]uint32{44: 1, 48: 1, 56: shortest, 60: last, 68: last} {
		order.PutUint32(header[offset:], value)
	}
	for offset := 80; offset < sector; offset += 4 {
		order.PutUint32(header[offset:], free)
	}

	sectors := make([]byte, sector)
	count := len(stream) / sector
	for index := range sector / 4 {
		next := uint32(free)
		switch {
		case index == 0:
			next = tableMark
		case index == 1 || index == count+firstSector-1:
			next = last
		case index < count+firstSector:
			next = uint32(index + 1)
		}
		order.PutUint32(sectors[index*4:], next)
	}

	directory := make([]byte, sector)
	for index, name := range []string{"Root Entry", "Workbook"} {
		entry := directory[index*entrySize:]
		copy(entry, utf16Text(name))
		order.PutUint16(entry[64:], uint16(2*len(name)+2))
		entry[66] = byte(5 - 3*index) // the root is of kind 5, and a stream of kind 2
		for _, offset := range []int{68, 72, 76} {
			order.PutUint32(entry[offset:], free)
		}
	}
	order.PutUint32(directory[76:], 1)
	order.PutUint32(directory[116:], last)
	order.PutUint32(directory[entrySize+116:], firstSector)
	order.PutUint32(directory[entrySize+120:], uint32(len(stream)))
	return slices.Concat(header, sectors, directory, stream)
}
