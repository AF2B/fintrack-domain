package table_test

import (
	"archive/zip"
	"bytes"
	"io"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/table"
)

// The file .ods of testdata was written by another program (odfpy), with
// synthetic data.
func TestDocument(t *testing.T) {
	sheets := read(t, file(t, "entries.ods"))

	require.Len(t, sheets, 1, "the hidden sheet stays out")
	require.Equal(t, "Lançamentos", sheets[0].Name)
	require.Equal(t, []table.Row{
		{Number: 1, Cells: []table.Cell{{Text: "Minhas contas"}}},
		{Number: 4, Cells: []table.Cell{{Text: "Data"}, {Text: "Descrição"}, {Text: "Valor"}, {Text: "Observação"}}},
		{Number: 5, Cells: []table.Cell{
			{Text: "2026-04-10"}, {Text: "Feira do sábado na praça"}, {Text: "-1234.5", IsNumber: true},
		}},
		{Number: 6, Cells: []table.Cell{{Text: "11/04/2026"}, {}, {Text: "1.234"}}},
		{Number: 7, Cells: []table.Cell{{Text: "11/04/2026"}, {}, {Text: "1.234"}}},
	}, sheets[0].Rows)
}

func TestDocumentsThatCannotBeRead(t *testing.T) {
	const body = `<table name="a"><table-row number-rows-repeated="999999"><table-cell><p>x</p></table-cell></table-row></table>`
	tests := []struct {
		name  string
		parts map[string]string
		want  error
	}{
		{"password", map[string]string{"META-INF/manifest.xml": "<encryption-data/>", "content.xml": "\x01"}, table.ErrProtected},
		{"broken", map[string]string{"content.xml": "<table><table-row><table-cell>"}, table.ErrUnreadable},
		{"without end", map[string]string{"content.xml": body}, table.ErrTooLong},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			_, err := table.Read(zipped(t, test.parts))
			require.ErrorIs(t, err, test.want)
		})
	}
}

func TestStatement(t *testing.T) {
	const header = "OFXHEADER:100\r\nDATA:OFXSGML\r\nCHARSET:1252\r\n\r\n"
	const open = header + "<OFX>\n<BANKTRANLIST>\n"
	tests := []struct {
		name, content string
		want          [][]string
	}{
		{
			"tags that never close",
			open + "<STMTTRN>\n<TRNTYPE>DEBIT\n<DTPOSTED>20260410120000[-3:BRT]\n<TRNAMT>-1234.50\n<MEMO>PADARIA & CIA\n</STMTTRN>\n" +
				"<STMTTRN>\n<DTPOSTED>20260411\n<TRNAMT>10,5\n<NAME>JOANA\n<MEMO>PIX RECEBIDO\n</STMTTRN>\n</BANKTRANLIST>",
			[][]string{{"20260410", "PADARIA & CIA", "", "1234.50"}, {"20260411", "JOANA PIX RECEBIDO", "10.5"}},
		},
		{
			"one line, in the second version",
			`<?xml version="1.0"?><?OFX OFXHEADER="200"?><OFX><STMTTRN><DTPOSTED>20260410</DTPOSTED><TRNAMT>-1</TRNAMT>` +
				`<NAME>A &amp; B</NAME><MEMO>A &amp; B LTDA</MEMO></STMTTRN></OFX>`,
			[][]string{{"20260410", "A & B LTDA", "", "1"}},
		},
		{
			"without the end of the transactions",
			open + "<STMTTRN><DTPOSTED>20260410<TRNAMT>+1<MEMO>a\n<STMTTRN><DTPOSTED>20260411<TRNAMT>-2<MEMO>b\n</BANKTRANLIST><MEMO>c",
			[][]string{{"20260410", "a", "1"}, {"20260411", "b", "", "2"}},
		},
		{"letters that change size in lower case", open + "ȺȺȺİİ<stmttrn><trnamt>1<memo>é", [][]string{{"", "é", "1"}}},
		{
			"thousands, as a person writes them",
			open + "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1.050,10<MEMO>a</STMTTRN><STMTTRN><DTPOSTED>20260411<TRNAMT>2,001,050.10<MEMO>b</STMTTRN>",
			[][]string{{"20260410", "a", "", "1050.10"}, {"20260411", "b", "2001050.10"}},
		},
		{
			"no sign at all: the type tells the direction",
			open + "<STMTTRN><TRNTYPE>DEBIT<TRNAMT>5<MEMO>a</STMTTRN><STMTTRN><TRNTYPE>CREDIT<TRNAMT>6<MEMO>b</STMTTRN>",
			[][]string{{"", "a", "", "5"}, {"", "b", "6"}},
		},
		{
			"with signs, the type does not matter",
			open + "<STMTTRN><TRNTYPE>DEBIT<TRNAMT>5<MEMO>a</STMTTRN><STMTTRN><TRNTYPE>DEBIT<TRNAMT>-6<MEMO>b</STMTTRN>",
			[][]string{{"", "a", "5"}, {"", "b", "", "6"}},
		},
		{
			"no sign at all: every type that takes money out",
			open + "<STMTTRN><TRNTYPE>PAYMENT<TRNAMT>1<MEMO>a</STMTTRN><STMTTRN><TRNTYPE>fee<TRNAMT>2<MEMO>b</STMTTRN>" +
				"<STMTTRN><TRNTYPE>DEP<TRNAMT>3<MEMO>c</STMTTRN><STMTTRN><TRNTYPE>DIRECTDEBIT<TRNAMT>4<MEMO>d</STMTTRN>",
			[][]string{{"", "a", "", "1"}, {"", "b", "", "2"}, {"", "c", "3"}, {"", "d", "", "4"}},
		},
		{"no name at all", open + "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1</STMTTRN>", [][]string{{"20260410", "Sem descrição", "", "1"}}},
		{
			"text that is not markup",
			open + "<STMTTRN><DTPOSTED><![CDATA[20260410]]></DTPOSTED><TRNAMT>-1</TRNAMT><MEMO> <![CDATA[A & <B> &amp; C]]></MEMO></STMTTRN>",
			[][]string{{"20260410", "A & <B> &amp; C", "", "1"}},
		},
		{
			"attributes in the root",
			"<?xml version=\"1.0\"?>\n<OFX xmlns=\"http://ofx.net/types/2003/04\">\n<STMTTRN><DTPOSTED>20260410</DTPOSTED><TRNAMT>-1</TRNAMT><MEMO>a</MEMO></STMTTRN></OFX>",
			[][]string{{"20260410", "a", "", "1"}},
		},
		{
			"a space after the sign",
			open + "<STMTTRN><DTPOSTED>20260410<TRNAMT>- 1.050,10<MEMO>a</STMTTRN><STMTTRN><DTPOSTED>20260411<TRNAMT>+ 2<MEMO>b</STMTTRN>",
			[][]string{{"20260410", "a", "", "1050.10"}, {"20260411", "b", "2"}},
		},
		{"an ampersand of the bank", open + "<STMTTRN><DTPOSTED>20260410<TRNAMT>-1<MEMO>B&REG LTDA &lt;1&gt; &#233;</STMTTRN>", [][]string{{"20260410", "B&REG LTDA <1> é", "", "1"}}},
		{"no transaction", open, [][]string{}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			rows := read(t, []byte(test.content))[0].Rows
			require.Equal(t, []string{"Data", "Descrição", "Entrada", "Saída"}, texts(rows[0]))
			found := make([][]string, 0, len(rows))
			for _, row := range rows[1:] {
				found = append(found, texts(row))
			}
			require.Equal(t, test.want, found)
		})
	}
	lines := read(t, []byte(tests[0].content))[0].Rows
	require.Equal(t, 7, lines[1].Number, "the line of the file, to find it")
	require.Equal(t, 13, lines[2].Number)

	_, err := table.Read([]byte(open + "<STMTTRN><DTPOSTED>20260410</STMTTRN>"))
	require.ErrorIs(t, err, table.ErrUnreadable, "never invents an amount")
}

func zipped(t *testing.T, parts map[string]string) []byte {
	t.Helper()
	var content bytes.Buffer
	archive := zip.NewWriter(&content)
	for name, text := range parts {
		part, err := archive.Create(name)
		require.NoError(t, err)
		_, err = io.Copy(part, strings.NewReader(text))
		require.NoError(t, err)
	}
	require.NoError(t, archive.Close())
	return content.Bytes()
}
