#!/usr/bin/env node
/*
 * pdf-validate - the files the PDF classes write, for validators outside.
 *
 * The unit tests compare operators; whether a viewer, an archive or an
 * e-invoice portal accepts a file only a validator of its own can say. This
 * script prints files with the transpiled classes (run `npm run
 * auto_transpile` first) and writes them into a folder:
 *
 *   pdfa-3b.pdf      a form as PDF/A-3b: texts in an embedded TrueType font,
 *                    a GS1-128 barcode, a table with a Code 128 and a QR
 *                    column, a line, a rectangle, a bookmark
 *   factur-x.pdf     the same with a Factur-X invoice attached (MINIMUM)
 *   factur-x.xml     the invoice XML that is attached
 *
 *   node .github/scripts/pdf-validate.mjs <folder> <font.ttf>
 *
 * The workflow pdf_validate.yaml hands them to Mustang (mustangproject.org),
 * which validates PDF/A with veraPDF and the Factur-X file as a whole.
 */
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
const [folder, fontFile] = process.argv.slice(2);
if (!folder || !fontFile) {
  console.error('usage: node .github/scripts/pdf-validate.mjs <folder> <font.ttf>');
  process.exit(2);
}
const output = path.join(ROOT, 'node', 'output');
if (!fs.existsSync(path.join(output, 'init.mjs'))) {
  console.error('pdf-validate: run npm run auto_transpile first');
  process.exit(2);
}

const init = await import(pathToFileURL(path.join(output, 'init.mjs')).href);
await init.initializeABAP();
const load = async (name) => (await import(pathToFileURL(path.join(output, 'project', `${name}.clas.mjs`)).href))[name];
const form = await load('zabaputil_cl_util_pdf_form');

const str = (value) => {
  const result = new abap.types.String();
  result.set(value);
  return result;
};
const xstr = (bytes) => {
  const result = new abap.types.XString();
  result.set(Buffer.from(bytes).toString('hex').toUpperCase());
  return result;
};
const bytes = (value) => Buffer.from(value.get(), 'hex');

// the form as its text: what stringify( ) writes and parse( ) reads
const font = fs.readFileSync(fontFile);
const element = (fields) => `<item>${Object.entries(fields).map(([k, v]) => `<${k}>${v}</${k}>`).join('')}</item>`;
const text = '<form version="1">' +
  '<NAME>validate</NAME><TITLE>Delivery note 80004711</TITLE><FORMAT>A4</FORMAT><ORIENTATION>P</ORIENTATION>' +
  '<MARGIN_LEFT>20</MARGIN_LEFT><MARGIN_TOP>20</MARGIN_TOP><MARGIN_RIGHT>20</MARGIN_RIGHT><MARGIN_BOTTOM>20</MARGIN_BOTTOM>' +
  '<FOOTER>Page {page} of {pages}</FOOTER>' +
  `<FALLBACK_FONT>${font.toString('base64')}</FALLBACK_FONT><PDFA>X</PDFA>` +
  '<T_ELEMENT>' +
  element({ TYPE: 'TEXT', TEXT: 'Delivery note 80004711', SIZE: '16', BOOKMARK: '1' }) +
  element({ TYPE: 'TEXT', TEXT: 'Grüße aus Köln - Zażółć gęślą jaźń - Ελληνικά', SIZE: '10' }) +
  element({ TYPE: 'BARCODE', TEXT: '(00)34012345000000001', H: '15', SIZE: '8' }) +
  element({ TYPE: 'SPACE', H: '4' }) +
  element({
    TYPE: 'TABLE', SOURCE: 'T_ITEMS', SIZE: '9',
    T_COLUMN: element({ NAME: 'POSNR', TITLE: 'Pos', WIDTH: '15', ALIGN: 'R' }) +
              element({ NAME: 'ARKTX', TITLE: 'Text', ALIGN: 'L' }) +
              element({ NAME: 'MATNR', TITLE: 'Material', WIDTH: '50', ALIGN: 'L', SYMBOLOGY: 'CODE128', HEIGHT: '8' }) +
              element({ NAME: 'MATNR', TITLE: 'QR', WIDTH: '20', ALIGN: 'C', SYMBOLOGY: 'QR' }),
  }) +
  element({ TYPE: 'LINE' }) +
  element({ TYPE: 'RECT', FIXED: 'X', X: '20', Y: '250', W: '170', H: '20', FILL: 'EEEEEE', SIZE: '1' }) +
  '</T_ELEMENT></form>';
const parsed = await form.parse({ val: str(text) });

// the data: the demo data class with its sample values - three rows, the
// material of each as Code 128
const data = await form.data_sample({ val: str('ZABAPUTIL_CL_UTIL_PDF_DEMO') });
const pdf = await form.build({ val: parsed, data });
fs.mkdirSync(folder, { recursive: true });
fs.writeFileSync(path.join(folder, 'pdfa-3b.pdf'), bytes(await pdf.get().render()));

// Factur-X MINIMUM: the smallest invoice the profile allows
const invoice = `<?xml version="1.0" encoding="UTF-8"?>
<rsm:CrossIndustryInvoice xmlns:qdt="urn:un:unece:uncefact:data:standard:QualifiedDataType:100" xmlns:ram="urn:un:unece:uncefact:data:standard:ReusableAggregateBusinessInformationEntity:100" xmlns:rsm="urn:un:unece:uncefact:data:standard:CrossIndustryInvoice:100" xmlns:udt="urn:un:unece:uncefact:data:standard:UnqualifiedDataType:100" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
  <rsm:ExchangedDocumentContext>
    <ram:BusinessProcessSpecifiedDocumentContextParameter>
      <ram:ID>A1</ram:ID>
    </ram:BusinessProcessSpecifiedDocumentContextParameter>
    <ram:GuidelineSpecifiedDocumentContextParameter>
      <ram:ID>urn:factur-x.eu:1p0:minimum</ram:ID>
    </ram:GuidelineSpecifiedDocumentContextParameter>
  </rsm:ExchangedDocumentContext>
  <rsm:ExchangedDocument>
    <ram:ID>90004711</ram:ID>
    <ram:TypeCode>380</ram:TypeCode>
    <ram:IssueDateTime>
      <udt:DateTimeString format="102">20261130</udt:DateTimeString>
    </ram:IssueDateTime>
  </rsm:ExchangedDocument>
  <rsm:SupplyChainTradeTransaction>
    <ram:ApplicableHeaderTradeAgreement>
      <ram:BuyerReference>4711</ram:BuyerReference>
      <ram:SellerTradeParty>
        <ram:Name>ACME Corporation</ram:Name>
        <ram:PostalTradeAddress>
          <ram:CountryID>DE</ram:CountryID>
        </ram:PostalTradeAddress>
        <ram:SpecifiedTaxRegistration>
          <ram:ID schemeID="VA">DE123456789</ram:ID>
        </ram:SpecifiedTaxRegistration>
      </ram:SellerTradeParty>
      <ram:BuyerTradeParty>
        <ram:Name>Customer Ltd</ram:Name>
      </ram:BuyerTradeParty>
    </ram:ApplicableHeaderTradeAgreement>
    <ram:ApplicableHeaderTradeDelivery/>
    <ram:ApplicableHeaderTradeSettlement>
      <ram:InvoiceCurrencyCode>EUR</ram:InvoiceCurrencyCode>
      <ram:SpecifiedTradeSettlementHeaderMonetarySummation>
        <ram:TaxBasisTotalAmount>100.00</ram:TaxBasisTotalAmount>
        <ram:TaxTotalAmount currencyID="EUR">19.00</ram:TaxTotalAmount>
        <ram:GrandTotalAmount>119.00</ram:GrandTotalAmount>
        <ram:DuePayableAmount>119.00</ram:DuePayableAmount>
      </ram:SpecifiedTradeSettlementHeaderMonetarySummation>
    </ram:ApplicableHeaderTradeSettlement>
  </rsm:SupplyChainTradeTransaction>
</rsm:CrossIndustryInvoice>
`;
fs.writeFileSync(path.join(folder, 'factur-x.xml'), invoice);
const einvoice = await form.build({ val: parsed, data });
await einvoice.get().attach_invoice({ xml: xstr(Buffer.from(invoice, 'utf8')), level: str('MINIMUM') });
fs.writeFileSync(path.join(folder, 'factur-x.pdf'), bytes(await einvoice.get().render()));

for (const name of ['pdfa-3b.pdf', 'factur-x.pdf']) {
  console.log(`pdf-validate: ${name} ${fs.statSync(path.join(folder, name)).size} bytes`);
}
