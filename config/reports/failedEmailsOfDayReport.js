import { generateReportFromData } from '../helpers.js';
import { querySudo as query } from '@lblod/mu-auth-sudo';

export default {
  cronPattern: '0 56 8 * * *',
  name: 'failedEmailsOfDay',
  execute: async () => {
    const reportData = {
      title: 'Lijst gefaalde e-mails van de vorige dag',
      description:
        'Lists all emails that failed to be delivered on the previous day. The report is only generated when failed emails are found.',
      filePrefix: 'failed-emails-of-day'
    };
    console.log('Generate list of failed e-mails of the previous day report');

    const queryString = `
      PREFIX nmo: <http://www.semanticdesktop.org/ontologies/2007/03/22/nmo#>
      PREFIX nie: <http://www.semanticdesktop.org/ontologies/2007/01/19/nie#>
      PREFIX task: <http://redpencil.data.gift/vocabularies/tasks/>
      PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>

      SELECT ?emailUri ?messageSubject ?flow ?date ?state ?retries
      WHERE {
        GRAPH <http://mu.semte.ch/graphs/system/email> {
          <http://data.lblod.info/id/mailboxes/1> nie:hasPart ?folder .
          ?folder nie:title ?state .
          VALUES ?state { "outbox" "sending" "failbox" }

          ?emailUri nmo:isPartOf ?folder ;
            nmo:sentDate ?sentDate .

          OPTIONAL { ?emailUri nmo:messageSubject ?rawSubject }
          OPTIONAL { ?emailUri task:numberOfRetries ?retryCount }

          BIND(COALESCE(?rawSubject, "(no subject)") AS ?messageSubject)
          BIND(COALESCE(?retryCount, 0) AS ?retries)

          BIND(xsd:dateTime(REPLACE(STR(?sentDate), "Z", "")) AS ?date)
          BIND(xsd:date(NOW() - "P1D"^^xsd:duration) AS ?yesterday)

          FILTER(xsd:date(?date) = ?yesterday)

          BIND(IF(CONTAINS(?messageSubject, " - Nieuw bericht: "), "Berichtencentrum",
            IF(?messageSubject = "Automatische inzendingen vereisen uw aandacht", "Toezicht",
            IF(CONTAINS(?messageSubject, "Nieuwe inzending"), "Databank Erediensten",
            "Other"))) AS ?flow)

          BIND(IF(?state = "failbox", 0,
            IF(?state = "sending", 1, 2)) AS ?severity)
        }
      }
      ORDER BY ?severity DESC(?date)
    `;
    const queryResponse = await query(queryString);
    const data = queryResponse.results.bindings.map((row) => {
      return {
        emailUri: row.emailUri.value,
        messageSubject: row.messageSubject.value,
        flow: row.flow.value,
        date: row.date.value,
        state: row.state.value,
        retries: row.retries.value
      };
    });

    if (data.length) {
      await generateReportFromData(
        data,
        ['emailUri', 'messageSubject', 'flow', 'date', 'state', 'retries'],
        reportData
      );
    } else {
      console.log(
        'No failed e-mails found for the previous day, no report generated'
      );
    }
  }
};
