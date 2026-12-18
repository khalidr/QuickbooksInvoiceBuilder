# QuickbooksInvoiceBuilder

Tools for recovering QuickBooks Online invoices from the Intuit audit log: rebuild deleted
invoices from their audit records, re-link the original payments, and report on or remove
invoices created by a third-party integration.

Written in Scala 2.13 with cats-effect, sttp and circe.

## Requirements

- JDK 11+ (tested with 17)
- sbt 1.10+

## Configuration

Settings live in `src/main/resources/application.conf`:

| Key | Description |
| --- | --- |
| `app.realmId` | Your QuickBooks company (realm) ID |
| `app.authorization` | `Intuit_APIKey` authorization header value |
| `app.cookieFile` | Classpath resource holding the QBO session cookie (default `cookie`) |
| `app.recoverDateRange` | Window of audit records to recover |

Environment overrides: `AUDIT_URL`, `ONLINE_BASE_URL` (e.g. to point at the sandbox).

Create the session cookie file (it is git-ignored):

```sh
cp src/main/resources/cookie.example src/main/resources/cookie
# then paste your QBO session cookie into it
```

Never commit real credentials, cookies or exported company data.

## Running

Each tool is a separate `IOApp` in `com.jcube.quickbooks`. Most prompt for their inputs
(file paths, dry-run mode, year filter) on stdin:

| Entry point | Purpose | Input |
| --- | --- | --- |
| `Main` | Rebuild deleted invoices from audit records fetched from the API | `app.recoverDateRange` |
| `FromFileMain` | Rebuild deleted invoices from an audit-record file | prompt |
| `FromInvoiceCsv` | Restore invoices listed in an invoice CSV report | prompt |
| `LinkPaymentsMain` | Link payments to restored invoices from an invoice CSV | prompt |
| `UnlinkPaymentsFromInvoices` | Unlink payments from invoices listed in a CSV | prompt |
| `CompareInvoices` | Compare restored invoices with non-restored ones sharing a DocNumber | prompt |
| `RemoveInvalidInvoices` | Delete non-restored duplicates of restored invoices | prompt |
| `BulkInvoiceDelete` | Batch-delete invoices by DocNumber | prompt |
| `LoadInvoicesFromFile` | Create invoices from exported invoice JSON | `logs/invoices_json.txt` |

```sh
sbt "runMain com.jcube.quickbooks.LinkPaymentsMain"
```

CSV reports are written to `logs/` (git-ignored).

A `Dockerfile` provides an sbt/JDK 17 build environment:

```sh
docker build -t qbo-invoice-builder .
docker run -it --rm qbo-invoice-builder   # opens a shell; then e.g. `sbt compile`
```

## Tests

```sh
sbt test
```

Some specs call the live QuickBooks API or read local files under `logs/`, and fail
without real credentials or those files; a couple of WireMock-based specs are also
currently failing.

All bundled test data is anonymized.

## License

[MIT](LICENSE)
