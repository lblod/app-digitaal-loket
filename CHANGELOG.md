# Changelog

# v1.230.1 (2026-12-28)
- Bump `deliver-email-service`: redirect fix [DL-7754]

## Deploy notes
```
drc up -d check-url
```
# v1.230.0 (2026-12-21)
- Show harvest metadata in frontend [DL-7436]
- Add `check-url-service` to show accessibility of url [DL-7568]
- Bump `worship-decisions-cross-reference` [DL-7690]
- Bump `deliver-email-service` [DL-7754]

## Deploy notes

Remove the image override for the `worship-decisions-cross-reference` from the `docker-compose.override.yml` on PROD.

```
drc restart resource dispatcher database migrations
drc up -d loket check-url dispatcher database worship-decisions-cross-reference deliver-email-service
```
# v1.229.5 (2026-11-25)
- Bump `download-url-service` to 1.3.1 to trust the new GlobalSign R46 certificate chain [DL-7701]

## Deploy notes
```
drc pull download-url && drc up -d download-url
```
# v1.229.4 (2026-11-20)
- ARW-122 - CVE-2026-132825 - ruby2ßhell. Multiple services were bumped (bis, fix in deploy)

## Deploy notes
```
drc up -d
```
# v1.229.3 (2026-11-20)
- Bump warning service berichtencentrum: Fixes [DL-7649].

## Deploy notes
```
drc up -d
```
# v1.229.2 (2026-11-20)
- Bump warning service berichtencentrum: Fixes [DL-7649].
- ARW-122 - CVE-2026-132825 - ruby2ßhell. Multiple services were bumped

## Deploy notes
```
drc up -d
```
# v1.229.1 (2026-10-22)

- Bump `clean-up-submission` service to allow vendors to remove submissions again, related to [DL-7553]
- Bump `vendor-data-distribution` service to have quicker partial and periodic healing [DL-7537]

## Deploy notes

```
docker compose up -d clean-up-submission vendor-data-distribution
```

# v1.229.0 (2026-10-05)
- Stop propagating soft-deleted/duplicate-marked worship mandatees to OP, WOP and DWH [OP-3859]
  - The worship-services-sensitive healing run (already in deploy notes) also retracts previously propagated invalidated mandatees from the consumers.
- Bump delta-producer-publication-graph-maintainer to 1.4.4 [OP-3859]
- Add invalidatie columns (verwijderd/duplicaat + reden) to the eredienst mandatarissen report [OP-3859]
- VDDS: change config (not retrieving vendor from submission itself, ignore sessions when looking for vendors)
- bump ipdc-bookmarks [DL-7577]
- Bump vendor-data-distribution service - periodic healing via cron job [DL-7536]

## Deploy notes

```
drc pull delta-producer-publication-graph-maintainer && drc up -d delta-producer-publication-graph-maintainer
drc pull ipdc-bookmarks && drc up -d ipdc-bookmarks
drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/worship-services-sensitive/healing-jobs
drc exec vendor-data-distribution curl -X POST http://localhost/heal
drc restart report-generation
drc up -d vendor-data-distribution
```

# v1.228.1 (2026-09-28)
- update `ipdc-ldes-consumer` [DL-7589]
- `ipdc-ldes-consumer`: increase SPARQL_BATCH_SIZE to `1000`

## Deploy notes
```bash
drc pull ipdc-ldes-consumer && drc up -d ipdc-ldes-consumer
```

# v1.228.0 (2026-09-14)
- Bump clean-up-submission service
- frontend [v1.15.1](https://github.com/lblod/frontend-loket/blob/v1.15.1/CHANGELOG.md),[v1.15.0](https://github.com/lblod/frontend-loket/blob/cd58dbbf4b570a96d89ce77971aad83773c28c7c/CHANGELOG.md#v1150-2026-08-20),[v1.14.4](https://github.com/lblod/frontend-loket/blob/26c8ce3e5c33d4ec2a0219f3b95e38404cc0e460/CHANGELOG.md#v1144-2026-08-20), [v1.14.3](https://github.com/lblod/frontend-loket/blob/26c8ce3e5c33d4ec2a0219f3b95e38404cc0e460/CHANGELOG.md#v1143-2026-08-07)
- Restrict available imam roles based on worship organisation status [DL-7485]
  - It's important to first deploy the migration on loket before deploying [DL-7485] on OP + wait for data flow to OP!
- Adding provenance triples to the export to OP, coming from the Worship Positions Harvester. Added extra proprties to erediensten flow.
  - see also: [DL-7435]
- fix mandate holders of duplicate rechtswege/grote helft mandates [OP-3851]
  - It's important to first deploy the migration on loket before deploying [OP-3851] on OP + wait for data flow to OP!
- Migrations for historic missing erediensten instances [DL-7531]
- Add link-adressenregister-uri service [OP-3873]
- Use refactored ACMIDM service [DGS-657]

## Deploy notes
!important: We updated the ACMIDM image. Double check that the testing passed since this is a sentitive service

```
drc up -d clean-up-submission frontend link-adressenregister-uri login
drc restart delta-producer-publication-graph-maintainer migrations resource op-public-consumer migrations-publication-triplestore
drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/worship-services-sensitive/healing-jobs
```

# v1.227.0 (2026-08-03)
- Bump download-url-service [DL-7447]
- In oprichting bestuursorgaan lifecycle OP [DL-7451]
- Frontend [v1.14.2](https://github.com/lblod/frontend-loket/blob/4b6e7594b9bc776ce30e0bba654dd2d4a40bc8f8/CHANGELOG.md#v1142-2026-07-27), [v1.14.1](https://github.com/lblod/frontend-loket/blob/4b6e7594b9bc776ce30e0bba654dd2d4a40bc8f8/CHANGELOG.md#v1141-2026-07-23), [v1.14.0](https://github.com/lblod/frontend-loket/blob/5490c9bce9da3fb964b359b618bb19de2418c397/CHANGELOG.md#v1140-2026-07-13), [v1.13.1](https://github.com/lblod/frontend-loket/blob/5490c9bce9da3fb964b359b618bb19de2418c397/CHANGELOG.md#v1131-2026-07-10)
- Bump lblod/ipdc-bookmarks-service:0.2.2 [DL-7478]
  - Unrelated change, but it was cluttering logs.
- Add support for invalidating worship mandatees [DL-7374]
- Bump vendor-login-service [DL-7452]
- Add berichtencentrum bookmark for representative organs [DL-7449]
- Bump frontend [DL-7449]
- bump enrich-submission-service: show 'Afschrift erkenningszoekende besturen' only for worship services 'in oprichting' [DL-7366]

## Deploy notes

```
drc restart migrations database dispatcher resource
drc up -d download-url change-event-management-loket loket ipdc-bookmarks vendor-login enrich-submission
drc restart deltanotifier
```

# v1.226.0 (2026-07-31)
 - added explicit healtchecks [DL-7466]

## Deploy notes
```
drc restart dispatcher
```

# v1.225.0 (2026-07-14)
- Update forms [DL-7470]

## Deploy notes
```
drc restart migrations && drc logs -ft --tail=200 migrations
drc up -d enrich-submission
```

# v1.224.8 (2026-07-13)

- Cleanup job that sets `nmo:sentDate` on submissions missing it, scoped to eredienst/toezicht-gebruiker org graphs and submissions modified after 2026-05-01. [DL-7478] [DL-7479]
  - Bump ipdc-bookmarks, the likely cause: erroring on deltas, botteling the whole delta-notification flow.
    - This combined with `https://github.com/lblod/frontend-loket/blob/d4e405d63958202350cc72d143c4e276ee522e8a/app/controllers/supervision/submissions/edit.js#L93`
      and deltas not clearing cache/resource by https://github.com/lblod/frontend-loket/blob/d4e405d63958202350cc72d143c4e276ee522e8a/app/controllers/supervision/submissions/edit.js#L140

## Deploy notes
```
drc restart migrations dbcleanup
drc up -d ipdc-bookmarks
```

# v1.224.7 (2026-07-10)
- Fixes related to cross-referencing: [DL-7456] [DL-7450]
## Deploy notes
```
drc up -d validate-submission worship-decisions-cross-reference
```

# v1.224.6 (2026-06-27)
  - More liberal query for the report of hanging submissions. [DL-7461]

## Deploy notes
```
drc restart report-generation
```

# v1.224.5 (2026-06-26)

- VDDS: optimise query for vendor and organisation info. A needed speedup after re-distrubition of vendor info in [PR #741](https://github.com/lblod/app-digitaal-loket/pull/741)! No ticket.
- Added a bunch of migrations to remove sessions [DL-7451]

## Deploy notes
```
drc restart migrations
drc restart vendor-data-distribution
drc exec vendor-data-distribution curl -X POST http://localhost/heal
```

# v1.224.4 (2026-06-26)
  - Bump worship-cross-referencing. [DL-7450]

## Deploy notes
```
drc up -d worship-decisions-cross-reference
```

# v1.224.3 (2026-06-26)
  - Bump submissions for export: added mini healing. [DL-7446]

## Deploy notes
```
drc up -d prepare-submissions-for-export
drc exec prepare-submissions-for-export wget --post-data=''  http://localhost/healing?since=2026-06-20
```

# v1.224.2 (2026-06-24)
  - Fix config vendor-login-service [DL-7446]
  - Clean up old sessions. (less heavy on database)

## Deploy notes
```
drc restart migrations
drc up -d vendor-login-service
```

# v1.224.1 (2026-06-24)
 - Bump vendor-login-service  see [PR#14](https://github.com/lblod/vendor-login-service/pull/14) and [DL-7446]
   - Issue with indexing, `public-r` should also be eagerly indexed.
   - Clean up old sessions.
## Deploy notes
```
drc restart migrations
drc up -d vendor-login-service
drc restart search
```

# v1.224.0 (2026-06-22)

- Add Cross Referencing rules on the BesluitType and BesluitDocumentType [DL-7202] [DL-7204] [DL-7325]
- Redistribute vendor information per organisation. Each organisation now only sees the vendor acting on its own behalf. [DL-7373]
- Fixes to validate-submission-service [DL-7411] [DL-7412]
- Make ldes-graph not public [DL-7401]
- Redistribute vendor information per organisation. Each organisation now only sees own vendor. [DL-7373]
- Ensure some missing submissions are flagged again [DL-7423]

## Deploy notes

**Important:** `validate-submission` could be hotfixed to a previous version in some environments. Revert changes to be able to checkout these most recent changes.

```
drc restart migrations migrations-publication-triplestore
drc up -d validate-submission worship-decisions-cross-reference loket
drc restart database identifier
```

Then search should be re-indexed

```
mu script search manage-indexes # follow the steps there. Re-index "public-services"
drc restart migrations
drc restart database search dbcleanup
```

# v1.223.1

- Fix dispatcher rules. Postfix: [DL-7316].

## Deploy notes

```
drc restart dispatcher
```

# v1.223.0

- Extra view for VDB specific mandatarissen  [DL-7316]
- Update non-sent-automatic-submissions report [DL-7336]
- Bump the vendor-data-distribution-service to deal with large datasets caused by Kaliope omzendbrieven [DL-7378]

## Deploy notes

```
drc up -d loket
drc restart migrations
drc restart database dispatcher resource search
drc restart report-generation
drc up -d vendor-data-distribution
drc exec vendor-data-distribution curl http://localhost/heal # This can take hours
```

# v1.122.0

- Conditionally redirect to the external login page [DL-7361]

## Deploy notes

### Production

Add the following environment variable to the docker-compose.override.yml file:

```yml
  loket:
    environment:
      EMBER_LOGIN_PAGE_REDIRECT_URL: "https://vlaanderen.be/loket-lokale-besturen"
```

### All environments

```
drc up -d loket
```

# v1.121.4 (2026-05-20)
 - Fix migration export gemeentewegen

## Deploy notes
```
drc restart migrations # (or up -d migrations on prod)
```


# v1.121.3 (2026-05-13)
  - Bump virtuoso [DL-7347]
  - Export gemeenteweg Decision Types and bump `prepare-submissions-for-export-service` [DL-7179]
  - Bump validate-submission-service [15](https://github.com/lblod/validate-submission-service/pull/15) seeAlso: DL-7200
  - Bump berichtencentrum-sync-with-kalliope to `v0.23.2` [DL-7253]
  - Bump frontend-loket [473](https://github.com/lblod/frontend-loket/pull/473)
## Deploy notes
```
drc up -d loket virtuoso prepare-submissions-for-export berichtencentrum-sync-with-kalliope
drc restart migrations
```

# v1.121.2 (2026-05-06)
  - Bump acm-login service [DL-7334]
## Deploy notes
```
drc up -d login-dashboard login-loket login-vendor-management
```

# v1.121.1 (2026-04-20)
    - Added missing bookmarks: berichtencentrum [DL-7304]
## Deploy notes
```
drc up -d ipdc-bookmarks;
drc restart migrations
```

# v1.121.0 (2026-04-17)

- Frontend [v1.10.0](https://github.com/lblod/frontend-loket/blob/c94c96240fb2cf49cd82cff5853700722a4cadda/CHANGELOG.md#v1100-2026-04-16)
- Bump frontend to v1.10.1 [DL-7300]

## Deploy notes

Add the following env variables to the loket service:

```yml
loket:
  environment:
    EMBER_NEW_LOKET_ANNOUN14CEMENT_TITLE: "Bekijk onze korte introductievideo"
    EMBER_NEW_LOKET_ANNOUNCEMENT_MESSAGE: "Het Loket zit in een nieuw jasje. Wil je snel op de hoogte zijn van de aanpassingen, bekijk dan <a class='au-c-link' target='_blank' href='https://abb-vlaanderen.gitbook.io/hoofdloket-handleiding-loket-lokale-besturen'>hier</a> onze korte introductievideo. Je vind er ook meer uitleg over onze toepassing."
```

You may need to tweak the messages if new ones are provided.

# v1.120.0 (2026-04-15)
 - IPDC Enrichment: Integrate the data changes in loket backend [DL-7161]
 - IPDC LDES consumer: change default `LDES_ENDPOINT_VIEW` from https://ipdc-ldes-mirror.lblod.info/ldes/ipdc-products to https://ipdc-ldes-mirror.lblod.info/feedbacksnapshots
 - Toezicht: improve form field "Links naar documenten" with file names and other metadata [DL-5428]
 - Frontend [v1.7.0](https://github.com/lblod/frontend-loket/blob/d120c7377f7a22e52aa8dba3a02baf311ec7e611/CHANGELOG.md#v170-2026-03-05), [v1.6.0](https://github.com/lblod/frontend-loket/blob/d120c7377f7a22e52aa8dba3a02baf311ec7e611/CHANGELOG.md#v160-2026-03-03)
 - Toezicht: bumped `import-submission` service to deal with filenames from VDB. [DL-5428]
 - Toezicht: add end date to BesluitType "Verlenging duurtijd van projectvereniging" [DL-7158]
 - Toezicht: already adjust rules for decision types in drop-down [DL-7165]
 - IPDC-enrich service: added datePublished to filter in the overview table [DL-7224]
 - Frontend [v1.9.0](https://github.com/lblod/frontend-loket/blob/5105dc22316dd456350bf5284683c33728358d09/CHANGELOG.md#v190-2026-04-09), [v1.8.0](https://github.com/lblod/frontend-loket/blob/5105dc22316dd456350bf5284683c33728358d09/CHANGELOG.md#v180-2026-03-24), [v1.7.1](https://github.com/lblod/frontend-loket/blob/5105dc22316dd456350bf5284683c33728358d09/CHANGELOG.md#v171-2026-03-24) [DL-7255]
 - Bumped `vendor-data-distribution-service` and rewrote the config [DL-7231]
 - Clean up Decision Types to remove duplicates from report 'Toezicht module: Meldingen' [DL-7258]
 - Changed scope for Concept and ConceptScheme in `uuid-generation-service` & removed generated uuid for representative organ [DL-7289]
 - Removed LEKP-forms from dropdown in Toezicht (from 01/05/2026) [DL-7222]

## Deploy notes
### Deployement prelude (all environments)
This version will still use `mu-auth`, and these specific steps from the 'prelude' are only needed because of this.

In `docker-compose.override.yml` ensure
```
  # (...)
  ipdc-ldes-consumer:
    environment:
      MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql"
      # DEV
      LDES_ENDPOINT_VIEW: "https://dev.ipdc-verrijking.lblod.info/ldes-feed/ipdc-enriched/1"
      # QA
      LDES_ENDPOINT_VIEW: "https://ipdc-verrijking.lblod.info/ldes-feed/ipdc-enriched/1"
      # PROD
      LDES_ENDPOINT_VIEW: "https://ipdc-verrijking.abb.vlaanderen.be/ldes-feed/ipdc-enriched/1"
```
```
drc stop ipdc-ldes-consumer
```
Then;
 - `DROP SILENT GRAPH <http://mu.semte.ch/graphs/ipdc/ldes-data>`

### All environments
```
rm -rf ./data/ldes-consumer/*.json
drc restart migrations resource search uuid-generation
# Wait until the process is complete
drc logs --tail 1000 -f migrations
drc up -d enrich-submission berichtencentrum-sync-with-kalliope delta-producer-publication-graph-maintainer ipdc-ldes-consumer download-url import-submission loket vendor-data-distribution
drc logs -f --tail=20 ipdc-ldes-consumer # And ensure it finishes
```
:warning: Finishing the initial might take a couple of hours.
To know if the initial sync is finished means checking IF there is a json file under `ls -al data/ldes-consumer/`.
As soon as there is a file; it should be ok.
:warning: :warning: If something goes wrong during initial sync, you will have to fiddle to get it started again:
  - `drc stop ipdc-ldes-consumer`
  - `rm -rf ./data/ldes-consumer/*.json`
  - Flush graph `<http://mu.semte.ch/graphs/ipdc/ldes-data>` in the database
  - `drc up -d ipdc-ldes-consumer`

### Deployement 'postlude' (all environments)

In `docker-compose.override.yml` *remove*
```
  # (...)
  ipdc-ldes-consumer:
    environment:
      MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql" # -> this
```
```
drc stop ipdc-ldes-consumer
```
Then search should be re-indexed.
```
mu script search manage-indexes # follow the steps there. Re-index "public-services"
```
Once done:
```
drc up -d
```
# v1.119.1 (2026-03-18)

 - Toezicht: add end date to BesluitType "Verlenging duurtijd van projectvereniging" [DL-7158]

## Deploy notes
```
drc restart migrations
drc up -d
```
# v1.119.0 (2026-03-18)
 - Toezicht: adjust rules for decision types [DL-7138]
 - Toezicht: adjust dropdown list 'Type dossier' - show only applicable decision types. See also: [DL-7022]
 - Toezicht: already adjust rules for decision types in drop-down [DL-7165]
 - Bump berichtencentrum-sync-with-kalliope to `v0.23.1` [DL-7083]
 - Bump `delta-producer-publication-graph-maintainer` to `1.4.3` [DL-7061]
 - Migration to add missing `rdf:type` and `mu:uuid` for ContactPoint addresses [DL-6784]

## Deploy notes
### Only on prod
Ensure `config/delta-producer/background-jobs-initiator/config.override.json`
```
  {
    "name": "worship-submissions",
     # (...)
    "disableHealingJobOperation": false
  }
```
And also
```
git checkout docker-compose.yml
```
### All environments
```
drc restart migrations
drc up -d enrich-submission berichtencentrum-sync-with-kalliope delta-producer-publication-graph-maintainer
```

# v1.118.3 (2026-03-12)
- Fixes some performance issues with the worship-sensitive-healing.
  - SeeAlso: [DL-7242]
## Deploy notes
```
drc up -d delta-producer-publication-graph-maintainer
```
# v1.118.2 (2026-02-23)
- Cutover download url VGC [DL-7211]

# v1.118.1 (2026-02-02)
 - Fix issue with URL in submissions not always displaying correctly. [DL-7151]
 - Fix issues with `download-url` [DL-7154]

## Deploy notes
### On prod only
Before deploy
```
git checkout docker-compose.yml
```
### All environments
```
drc up -d loket download-url
```

# v1.118.0 (2026-01-26)
 - Add missing predicates on Worship Services `op-public-consumer` [DL-6799]
 - Bump `lblod/sync-with-kalliope-error-notification-service:0.1.4`
 - Ensure budget for erediensten to toezicht ABB is not exported.
 - Added vendor name to export [OP-3682]
 - Add contactapp sessionrole for erediensten [DL-7049]
 - Bump frontend loket to `v1.5.2` [DL-7079]
 - Bump frontend loket to `v1.5.1` [DL-7121] [DL-7122]
 - Bump frontend loket to `v1.4.0` [DL-6750] [DL-7033] [DL-6815]
 - New Loket [DL-7017]
 - Bump download-url service: DL-7064
 - Added new filters `inzendingen voor toezicht` [DL-6322]
 - Add openproceshuis sessionrole for missing orgs used in mock-login [DL-7063]
 - Apply VGC workaround [DL-7105]

## Deploy notes
### dev/qa only: new loket -> update mapping for sub-apps
See: https://github.com/lblod/frontend-loket?tab=readme-ov-file#public-service-environment-url-mapping

#### Dev
```
EMBER_PUBLIC_SERVICE_URL_MAP: "https://databankerediensten.lokaalbestuur.vlaanderen.be,https://dev.databankerediensten.lokaalbestuur.lblod.info,https://organisaties.lokaalbestuur.vlaanderen.be,https://dev.organisaties.lokaalbestuur.lblod.info,https://lpdc.lokaalbestuur.vlaanderen.be/,https://test.lpdc.lokaalbestuur.lblod.info/,https://contactgegevens.lokaalbestuur.vlaanderen.be/,https://dev.contactgegevens-loket.lblod.info/,https://verenigingen.lokaalbestuur.vlaanderen.be/,https://dev.verenigingen-loket.lblod.info/,https://subsidiepunt.lokaalbestuur.vlaanderen.be/,https://dev.subsidiepunt.lblod.info/,https://openproceshuis.vlaanderen.be/,https://dev.openproceshuis.lblod.info/,https://mandatenbeheer.lokaalbestuur.vlaanderen.be,https://dev.mandatenbeheer.lblod.info/,https://datamonitoringtool.lokaalbestuur.vlaanderen.be/,https://datamonitoringtool.lblod.info/,https://ovam.vlaanderen.be/beheer-databank-risicolocaties,https://beheer-risicolocaties-test.ovam.be"
```
#### QA

```
EMBER_PUBLIC_SERVICE_URL_MAP: "https://databankerediensten.lokaalbestuur.vlaanderen.be,https://databankerediensten.lokaalbestuur.lblod.info,https://organisaties.lokaalbestuur.vlaanderen.be,https://organisaties.lokaalbestuur.lblod.info,https://lpdc.lokaalbestuur.vlaanderen.be/,https://test.lpdc.lokaalbestuur.lblod.info/,https://contactgegevens.lokaalbestuur.vlaanderen.be/,https://contactgegevens-loket.lblod.info/,https://verenigingen.lokaalbestuur.vlaanderen.be/,https://verenigingen-loket.lblod.info/,https://subsidiepunt.lokaalbestuur.vlaanderen.be/,https://subsidiepunt.lblod.info/,https://openproceshuis.vlaanderen.be/,https://openproceshuis.lblod.info/,https://mandatenbeheer.lokaalbestuur.vlaanderen.be,https://mandatenbeheer.lblod.info/,https://datamonitoringtool.lokaalbestuur.vlaanderen.be/,https://datamonitoringtool.lokaalbestuur.vlaanderen.be/,https://ovam.vlaanderen.be/beheer-databank-risicolocaties,https://beheer-risicolocaties-uat.ovam.be"

```
### Deployement prelude (all environments)
This version will still use `mu-auth`, and the steps described are only needed because of this.
In `docker-compose.override.yml` ensure
```
  loket:
    environment:
      EMBER_FEATURE_NEW_LOKET: "false"
  ipdc-ldes-consumer:
    environment:
      MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql"
```
#### Extra steps prod:
 - Ensure from `docker-compose.yml` the following is removed
 ```
   download-url:
     image: lblod/download-url-service:1.0.7-vgc-workaround.4
   automatic-submission:
    image: lblod/automatic-submission-service:2.0.4
 ```
#### Effective deploy
```
rm -rf ./data/ldes-consumer/*.json
drc restart migrations delta-producer-publication-graph-maintainer
# Wait until the process is complete
drc logs --tail 1000 -f migrations
drc restart op-public-consumer export-submissons database deltanotifier dispatcher migrations resource update-bestuurseenheid-mock-login
drc up -d
drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/vendor-management/healing-jobs
drc logs -f --tail=20 ipdc-ldes-consumer # And ensure it finishes
```
:warning: Finishing the initial might take a couple of hours.
To know if the initial sync is finished means checking IF there is a json file under `ls -al data/ldes-consumer/`.
As soon as there is a file; it should be ok.
:warning: :warning: If something goes wrong during initial sync, you will have to fiddle to get it started again:
  - `drc stop ipdc-ldes-consumer`
  - Flush graph `<http://mu.semte.ch/graphs/ipdc/ldes-data>` in the database
  - `drc up -d ipdc-ldes-consumer`

### Deployement 'postlude' (all environments)

In `docker-compose.override.yml` remove
```
  loket:
    environment:
      EMBER_FEATURE_NEW_LOKET: "false"
  ipdc-ldes-consumer:
    environment:
      MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql"
```
```
drc stop ipdc-ldes-consumer
```
Then search should be re-indexed.
```
mu script search manage-indexes # follow the steps there. Re-index "public-services"
```
Once done:
```
drc up -d ipdc-ldes-consumer loket
```

# v1.117.0 (2025-11-07)
- Bump email deliver service [DL-6792]
- update lekp forms [DL6988]
- Bump download-url [DL-7010]
## Deploy notes
```
drc up -d download-url
drc up -d deliver-email-service
drc up -d enrich-submission
drc restart migrations && drc logs -ft --tail=200 migrations
```
:warning: `download-url` has been hot bumped on prod in `docker-compose.override.yml`, please remove this entry.
# v1.116.1 (2025-10-15)
- Ensure vendor-login keeps previous behaviour. [DL-6959]
- Bump frontend

## Deploy notes
```
drc up -d vendor-login loket
```
On prod: you will have to remove the manually bumped version of vendor-login in `docker-compose.yml`
## v1.116.0 (2025-10-09)
### General

- Add support for OAuth scopes to meldingplicht API [DL-6724]
- Updated export config for toezicht [DL-6706]
- Version bump berichtencentrum-sync-with-kalliope-service [DL-6706]
- Ensure to use latest version of automatic-submission and berichtencentrum-melding [DL-6543]

### Deploy Notes

```
drc restart export-submissions
drc up -d berichtencentrum-sync-with-kalliope automatic-submission download-url
drc pull automatic-submission download-url
```
## v1.115.4 (2025-10-07)
- Fix build issue delta-producer-publication-graph-maintainer.
### Deploy instructions

```
drc up -d delta-producer-publication-graph-maintainer
```
#### Notes for Prod
Don't forget to remove `delta-producer-publication-graph-maintainer` tag in `docker-compose.override.yml`

## v1.115.3 (2025-10-07)
- Fix issue delta-producer-publication-graph-maintainer: pagination did not work for file-diffing flow.
### Deploy instructions
```
drc up -d delta-producer-publication-graph-maintainer
```

## v1.115.2 (2025-10-01)
- Fix delta-config mu-auth
### Deploy instructions
```
drc restart database deltanotifier

```
## v1.115.1 (2025-10-01)
- Revert to mu-auth. Still some improvements needed in sparql-parser
  - See also https://github.com/lblod/app-digitaal-loket/pull/685
### Deploy Notes
```
drc up -d database
```
## v1.115.0 (2025-09-19)
- Check vendor API key against database hash [DL-6543]
### Deploy instructions
#### Vendor key hash feature
##### Preparation
```
drc pull vendor-login
mu script vendor-login hash-vendor-api-keys
```
Then insert the content of the migration, written in the console by the script, to a local migration file
##### Actual deploy
```
drc restart migrations
drc up -d vendor-management vendor-login automatic-submission berichtencentrum-melding
drc restart delta-producer-publication-graph-maintainer
drc exec delta-producer-background-jobs-initiator curl -X http://localhost/vendor-management/healing-jobs
drc restart resource cache
```
##### Post deploy cleanup

Delete the local migration with the keys and key hashes from the server

## v1.114.1 (2025-09-19)

- Hotfix 'afwijking principes regiovorming' from BesluitDocumentType to BesluitType [DL-6775]

## v1.114.0 (2025-09-18)
- Add a consumer workaround to delete strings with special characters consumed from OP and fix current data [DL-6701]
- Reorganize op consumer configuration files by type of resource to ease debugging [DL-6701]
- Removed submission from kapel O.-L.-Vrouw Onbevlekt Hart van Maria in
  Roosdaal/Borchtlombeek via Aartsbisdom Mechelen-Brussel that could not be
  sent in [DL-6696]
- Swap `mu-auth` for `sparql-parser` [DL-6755]
- Bump worship-decisions-cross-reference-service see [#10](https://github.com/lblod/worship-decisions-cross-reference-service/pull/10) [DL-6782]
- Added missing mapping rule: `ere:wordtBediendDoor` see [DL-6755](https://binnenland.atlassian.net/browse/DL-6755?focusedCommentId=145178&sourceType=mention)
- Convert 'afwijking principes regiovorming' from BesluitDocumentType to BesluitType [DL-6775]

### Deploy instructions

```
drc up -d database worship-decisions-cross-reference
drc up -d enrich-submission
drc restart migrations && drc logs -ft --tail=200 migrations
drc restart op-public-consumer berichtencentrum-sync-with-kalliope
```
:warning: on prod, you will have to to remove the 'hot-deploy' of `database worship-decisions-cross-reference` by doing a `git checkout docker-compose.yml`

## v1.113.2 (2025-08-25)

- Bump berichtencentrum-email-notification-service [DL-6471](https://binnenland.atlassian.net/browse/DL-6471)
- Re-enable mocklogin rules for use in DEV and QA environments. Although not
  needed in PROD and removed because of safety concerns, they were needed in
  DEV and QA. In PROD, there will be no service to respond to the requests.
- [DL-6773](https://binnenland.atlassian.net/browse/DL-6773)
   - Fix config beleidsdomeincodes
   - Add http://purl.org/dc/terms/modified

### Deploy instructions

```
drc restart dispatcher delta-producer-publication-graph-maintainer
drc up -d berichtencentrum-email-notification
```

## v1.113.1 (2025-07-14)

Some of these changes are also in v1.112.2, but this tag was created in
parallel of v1.113.0 and they didn't include each others changes. Mistakes
were made whith merging branches, so here is a re-release of what might have
been missed in one new all-including tag. Other changes where mistakenly added
to v1.113.0 but were not released yet.

NOTE: There is already a hotfix on the PROD server for the dispatcher rules
about the reports. Undo those changes, by changing `resources` back into
`cache`, and continue with the `git pull`.

### General

- Fix producer mandatarissen config; beleidsdomeincodes were not published correctly.
- Remove document in submission from Gemeente Avelgem [DL-6691]
- Bump frontend - change of base docker image [DL-6629] and allow users to update the modified date without any table changes [DL-6646]
- New Dashboard Loket didn't show most recent reports, rules where pointing to cache [DL-6729]

### Deploy instructions

```
drc up -d delta-producer-publication-graph-maintainer
drc restart migrations && drc logs -ft --tail=200 migrations
drc restart dispatcher
```

## 1.113.0 (2025-06-12)

### General

- Bump frontend updating privacy policy disclaimer [DL-5635]
- Bump dashboard frontend to `v1.8.0`. [DL-6588]
  - This includes the ACM and impersonation changes.
- Bump dashboard frontend to `v1.9.0`
  - This adds a feature to disable routes if not necessary for that
    application.
- Improve the dashboard setup
- Adds login services for all frontends. Originally for [DL-6588]. Added others
to unify the login services, and prepare for vendor management
- Dispatcher rules for all login services per frontend
- Bumped (and renamed!) login service for Loket Frontend
- Dispatcher rules: added accept types to certain dashboard rules to prevent
  JSON response on browser HTML requests.
- Remove option from codelist used in the 'lekp rapport - toelichting' form [DL-6613]
- Update form of LEKP - Fietspaden [DL-6612]
- Enable ACM/IDM logins for the vendor management frontend [DL-5759]

### Deploy instructions

**New version of Loket**

```
drc up -d loket
```

**Migrations for the form changes**
```
drc restart migrations && drc logs -ft --tail=200 migrations
drc up -d enrich-submission
```

**ACM/IDM updates**

Instead of 1 `login` service (for the Loket frontend), there are 3 (one for
each frontend) and the dashboard version has been bumped again.

**Adjust the `docker-compose.override.yml` to rename `login` to `login-loket`,
and make two new entries for `login-dashboard` and `login-vendor-management`.**

The deploy for this can be shortened to

```
docker compose up -d --remove-orphans
```

Make sure that the old `login` service is gone and three new services are
running (`login-loket`, `login-dashboard`, and `login-vendor-management`).

The dispatcher rules have been updated to accomodate running three frontends.
Yes, even Loket can be run through the dispatcher now. Restart it for the new
config.

```
docker compose restart dispatcher
```

**Removing controle**

On production, controle setup can be removed and everything should go through
the single identifier and dispatcher.

Because all frontends go through the sigle identifier, all virtual hosts should
be configured on it and no longer on the frontends themselves.

### Vendor management
- move the VIRTUAL_HOST and LETSENCRYT_* environment variables from the vendor-management to the identifier service
  > Note that the host names for the QA and PROD dashboards will be different now.
  > QA: https://vendor-management.loket.lblod.info
  > PROD: https://vendor-management.loket.lokaalbestuur.vlaanderen.be
- add the correct ACM/IDM environment variables to the vendor-management and  login-vendor-management services.

Once everything is updated in the docker-compose.override.yml file you need to `up -d` and restart some services.
- `drc up -d vendor-management login-vendor-management identifier`
- `drc restart dispatcher resource cache database update-bestuurseenheid-mock-login`

## 1.112.2 (2025-06-17)
### General
 - Fix producer mandatarissen config; beleidsdomeincodes were not published correctly.
### Deploy instructions

```
drc up -d delta-producer-publication-graph-maintainer
```

## 1.112.1 (2025-05-28)

### General

- Fix municipalities not able to reference worship service document when the CKB is inactive [DL-6614]

### Deploy instructions

```
drc up -d worship-decisions-cross-reference
```

## 1.112.0 (2025-05-23)

### General

- Added new form 'melding interne beslissing tot samenvoeging' [DL-6361]
- Added next rapportperiode for Meerjarenplan(aanpassing) [DL-6597]

### Deploy instructions

```
drc restart migrations && drc logs -ft --tail=200 migrations
drc up -d enrich-submission berichtencentrum-sync-with-kalliope prepare-submissions-for-export
```

## 1.111.0 (2025-04-25)

### General

- Add missing `labels` key for some services. [DL-6490]
- Reorganize delta consumers config to harmonize with the ecosystem
- Opt out of VDDS deltas for `resource` and `toezicht-flattened-form-data-generator`.
- Heal mock-login accounts name when updated in OP [DL-6482]
- Bump VDDS (vendor-data-distribution-service) for more async processing and
  reduced load on database/Virtuoso. [DL-6595]
- Update multiple forms. [DL-6602] [DL-6486] [DL-6487] [DL-6488]

#### Frontend

- `v0.100.0` (DL-6354, DL-6522, DL-6240): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v01000-2025-04-17

### Deploy Instructions

**For the updated configuration of the consumers**

```
drc up -d op-public-consumer eredienst-mandatarissen-consumer
```

**For the opt out of VDDS deltas**

```
drc restart deltanotifier
```

**Bump of the VDDS and to run healing**

Set the VDDS healing operations directly onto Virtuoso. See the environment
variable config here:
https://github.com/lblod/vendor-data-distribution-service?tab=readme-ov-file#environment-variables,
and run the new deploy and (full) healing commands. This healing can take a
while; perhaps something for after work hours?

```
docker compose up -d vendor-data-distribution
docker compose exec vendor-data-distribution curl -X POST http://localhost/healing
```

**For the healing of mock-login account names**

```
drc up -d update-bestuurseenheid-mock-login
```

**For updating the forms**

```
drc restart migrations && drc logs -ft --tail=200 migrations
drc up -d enrich-submission
```

**For the OVAM card**
Ensure the environment variables are correctly set for `loket`, e.g. :
```
loket:
  environment;
    EMBER_OVAM_URL: "https://beheer-risicolocaties.ovam.be"
```

The following links;

- DEV: "https://beheer-risicolocaties-test.ovam.be"
- QA: "https://beheer-risicolocaties-uat.ovam.be"
- PROD: "https://beheer-risicolocaties.ovam.be"

## 1.110.0 (2025-03-20)

### General

- Update mandatarissen producer to stop producing what OP produces [DL-6210]
- Update mandatarissen producer to stop producing what OP produces [DL-6210]
- Update leidinggevenden producer to stop producing what OP produces [DL-6449]
- Bump deliver-bbcdr [DL-6481]
- Stop production of `Location` in export-submissios.
  - See also: [DL-6496]

### Deploy instructions

**General**

Ensure on production, the line `image: lblod/deliver-bbcdr-rapporten-service:0.4.0-rc.1` in `docker-compose.override.yml` is removed.

**For the updated mandatarissen and leidinggevenden producer configuration**

```
drc up -d op-public-consumer eredienst-mandatarissen-consumer
drc restart migrations-publication-triplestore delta-producer-publication-graph-maintainer migrations export-submissions
```

## 1.109.2 (2025-03-19)

- Bump `berichtencentrum-sync-with-kalliope` to `v0.22.4`. [DL-6493]

### Deploy Notes

```
drc up -d berichtencentrum-sync-with-kalliope
```

## 1.109.1 (2025-03-18)

- Bump `berichtencentrum-sync-with-kalliope` to `v0.22.3`. [DL-6493]

### Deploy Notes

```
drc up -d berichtencentrum-sync-with-kalliope

```

## 1.109.0 (2025-02-27)

### General

- Add `migrations-publication-triplestore` as a migration service for the publication-triplestore [DL-6349]
- Re-export 12 submissions and their related subjects, because they are missing from Worship Decisions Database, see migrations and deploy instructions [DL-6349]
- Update form 'Reglementen en verordeningen' decidableBy for 3 more admin units [DL-6357]
- Add `Opdrachthoudende vereniging met private deelname` classification type for mock-login roles and submission types. [DL-6384]
- Add report to detect harvested and non-harvested mandatarissen having the same position in the same organization. [DL-6342]
- Remove submissions export config replaced by op sync [DL-6394]
- Repair old cross referencing submissions from CKB's. These predate the cross referencing feature. [DL-6415]
- Add migration that removes three older, broken EredienstMandatarissen pointing to non-existing people and contact points [DL-5662]
- Add migration that removes two submissions from Gemeente Beveren that should have been submitted under the new fusie gemeente [DL-6431]
- Add migration that cleans up a duplicate person [DL-6378]
- Update semantic forms with `Opdrachthoudende vereniging met private deelname` classification. [DL-6447]
- Bump enrich-submission-serivce to show kbo numbers in dropdowns [DL-6416]
- Add migration that removes mock-logins (impersonation) for certain fusiegemeenten and their OCMWs, for mock-login repair [DL-6375]
- Delete user login sessions older than a month. [DL-6467]

### Deploy instructions

**New migrations**

```
drc restart migrations
```

**For re-exporting submissions**

- Pull and start the new service
  * `drc up -d migrations-publication-triplestore`
- Make sure migrations have run `drc logs --tail 1000 -f migrations-publication-triplestore`
- Run the following commands to send submissions to be marked for publication to Worship Decisions Database:

```
cd scripts/send-submissions-to-prepare-for-export/

echo 'http://data.lblod.info/form-data/95c393b0-07f1-11ef-8911-1be0e451139c
http://data.lblod.info/form-data/d86d0350-f8eb-11ee-8911-1be0e451139c
http://data.lblod.info/form-data/54e5ea70-f89a-11ee-8911-1be0e451139c
http://data.lblod.info/form-data/2fe55480-f710-11ee-8911-1be0e451139c
http://data.lblod.info/form-data/dc3c4ab0-e048-11ee-8911-1be0e451139c' > form-data-uris.txt

./run.sh

rm form-data-uris.txt

# Make sure that the prepare service has processed everything
# This can take about 2 minutes
drc logs --tail 1000 -f prepare-submissions-for-export
```

- Start healing on the `delta-producer-publication-graph-maintainer` via the `delta-producer-background-jobs-initiator`
  * `drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/worship-submissions/healing-jobs`
  * This can also take a while, up to an hour.

**For adding new classification type**

- `drc restart update-bestuurseenheid-mock-login migrations && drc logs -ft --tail=200 migrations`
- `drc restart resource cache`

**For the report**

- `drc restart report-generation`

**For repairing CKB cross referencing submissions**

**NOTE:** the following instructions have already been executed by a previous section.

- Start healing on the `delta-producer-publication-graph-maintainer` via the `delta-producer-background-jobs-initiator`
  * `drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/worship-submissions/healing-jobs`
  * This can also take a while, up to an hour.

**For updating the semantic forms**

- `drc up -d enrich-submission`

**For repairing mock-logins (and impersonation)**

- `drc exec update-bestuurseenheid-mock-login curl -X POST http://localhost/heal-mock-logins`

**For adding the new cleanup job**

```shell
drc restart migrations && drc logs -ft --tail=200 migrations
```

Make sure `dbcleanup` is not currently executing a job:
```shell
drc stop dbcleanup && drc up -d dbcleanup && drc logs -ft --tail=200 dbcleanup
```

## 1.108.3 (2025-02-26)
### General
 - Fix load issue with healing submission.
  - Also updated config in worship-submission, so we won't run into it later
    - [DL-6469]
### Deploy Notes
```
drc up -d delta-producer-publication-graph-maintainer
```
## 1.108.2 (2025-02-24)
### General
- Cleanup submission export config. [DL-6469]
### Deploy Notes
```
drc restart export-submissions
```
## 1.108.1 (2025-02-04)

- Bump vendor-data-distribution

### Deploy instructions

```
drc up -d vendor-data-distribution
```

## 1.108.0 (2025-01-24)

### General

- Bump frontend including data monitoring tool card [DL-6195]
- Update Semantic Forms for adjusted form Afschrift Erkenningszoekende besturen [DL-6276]
- Update frontend for showing rendered HTML in alert form field [DL-6276]
- Export betrokken lokale besturen with submissions [DL-6352]
- Simplify vendor data [DL-6328]
- Improve language tags on harvested data [DL-6286]
  * Bump eredienst-mandatarissen-consumer
  * Migrations to remove previously harvested data
- Add Jaarrekening PEVA form [DL-6284]
- Bump `berichtencentrum-sync-with-kalliope-service` [DL-6370]
- Bump `automatic-submission-service` [DL-6382]
- Fix bestuursorganen label.

#### Frontend

- `v0.99.3` (DL-5449): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0993-2025-01-07
- `v0.99.2` (DL-6276): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0992-2024-12-20
- `v0.99.1` & `v0.99.0` (DL-6195): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0991-2024-12-19

### Deploy notes

#### docker-compose.override.yml

##### Update in production only
If still present, remove the hard coded image of `berichtencentrum-sync-with-kalliope-service` in `docker-compose.override.yml`
```
  berichtencentrum-sync-with-kalliope:
    image: lblod/berichtencentrum-sync-with-kalliope-service:x.y.z # <-- this line
```
##### loket

Ensure the environment variables are correctly set for `loket`, e.g. :

```
loket:
  environment;
    EMBER_DATA_MONITORING_TOOL_URL: "https://datamonitoringtool.lokaalbestuur.vlaanderen.be/"
```

The following links;

- DEV: "https://datamonitoringtool.lblod.info/" (same as QA, this is normal, there is no dev monitoring tool)
- QA: "https://datamonitoringtool.lblod.info/"
- PROD: "https://datamonitoringtool.lokaalbestuur.vlaanderen.be/"

#### Docker commands

- `drc restart migrations`
- `drc up -d enrich-submission loket automatic-submission`
- `drc restart export-submissions`
- `drc restart vendor-data-distribution`
- `drc exec vendor-data-distribution curl -X POST http://localhost/healing`

For the resync of the harvested data:

- `drc restart migrations`

- Add the following overrides to the `eredienst-mandatarissen-consumer` in the `docker-compose.override.yml`:
  ```
  MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql"
  BYPASS_MU_AUTH_FOR_EXPENSIVE_QUERIES: "true"
  ```
- `drc stop dispatcher-worship-mandates` to speed up the initial sync later
- `drc up -d eredienst-mandatarissen-consumer`
- `drc exec eredienst-mandatarissen-consumer curl -X POST http://localhost/flush`
  * Wait for the flush to be successful `drc logs -f eredienst-mandatarissen-consumer`
- `drc exec eredienst-mandatarissen-consumer curl -X POST http://localhost/initial-sync-jobs`
  * Wait for the sync job to be successful `drc logs -f eredienst-mandatarissen-consumer`
- REMOVE the following overrides to the `eredienst-mandatarissen-consumer` in the `docker-compose.override.yml`:
  ```
  MU_SPARQL_ENDPOINT: "http://virtuoso:8890/sparql"
  BYPASS_MU_AUTH_FOR_EXPENSIVE_QUERIES: "true"
  ```
- `drc up -d eredienst-mandatarissen-consumer`
-  Ensure in `docker-compose.override.yml` the following:
   ```
    dispatcher-worship-mandates:
      links:
        - virtuoso:database
   ```
- `drc up -d dispatcher-worship-mandates`
  * Inspect that this dispatcher is working `drc logs -f dispatcher-worship-mandates`
  * This can take a couple of hours.
- Once finished, ensure in `docker-compose.override.yml` the following lines are removed:
   ```
    dispatcher-worship-mandates:
      links:
        - virtuoso:database # i.e. the link shoud be removed, it could be other config is there too, keep this.
   ```
- `drc up -d dispatcher-worship-mandates`

## 1.107.3
- Remove old decision type from toezicht decision scheme [DL-6366]
### Deploy notes
#### Docker commands
- `drc restart migrations`
- `drc up -d loket`

## 1.107.2 (2025-01-09)
 - Bump op-public-consumer [DL-6347]
### General
## 1.107.1 (2025-01-08)
### Eredienst mandatenbeheer & Eredienst bedienarenbeheer
- Fix an issue where secondary phone numbers couldn't be deleted [DL-5355]

### Deploy notes
#### Docker Commands
- `drc restart resource cache`

## 1.107.0 (2024-12-13)

### General

- Adjust anomalies in names [DL-6278]
- Submissions cross referencing [DL-5814]
- Add kerkenbeleidsplan form [DL-6235]
- Erediensten Dispatching from harvester, for OLV Temse [DL-6280]
  - Includes 3 migrations and perform a restart such that dispatching is automatically started.
- Remove wrong labels for some bestuurseenheden. [DL-6323]
- Correct failed status URI for authentication data cleanup job. [DL-6341]

### Deploy notes

#### docker-compose.override.yml

##### worship-decisions-cross-reference

Ensure the environment variables are correctly set for `worship-decisions-cross-reference`, e.g. :

```
worship-decisions-cross-reference:
  environment;
    WORSHIP_DECISIONS_BASE_URL: "https://databankerediensten.lokaalbestuur.vlaanderen.be/search/submissions/"
```
The following links;
- DEV: "https://dev.databankerediensten.lokaalbestuur.lblod.info/search/submissions/"
- QA: "https://databankerediensten.lokaalbestuur.lblod.info/search/submissions/"
- PROD: "https://databankerediensten.lokaalbestuur.vlaanderen.be/search/submissions/"

#### Docker Commands

- `drc restart migrations && drc logs -ft --tail=200 migrations`
- `drc restart dispatcher resource cache vendor-data-distribution delta-producer-publication-graph-maintainer`
- `drc restart dispatcher-worship-mandates` # For "healing" erediensten positions after migrations
- `drc up -d`

## 1.106.0 (2024-11-18)
### General
#### Toezicht
 - Update rules for form `Besluit AGB/APB over retributies` [DL-5977]
#### Data
 - OP-consumer has been extend to ingest everything that is produced by delta-stream `op-public-consumer`
#### Frontend
 - `v0.97.3` (DGS-383): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0973-2024-09-24
### Subsidies
- Remove all Subsidies services, configuration and old migration files
### BBC
 - Bump package-bbcdr [DL-6193]. (It basically adds a `DISTINCT` to ``SELECT` queries)

### Deploy notes

```
drc down;
```
Update `docker-compose.override.yml` to:

```
  op-public-consumer:
    environment:
      DCR_SYNC_BASE_URL: "https://organisaties.abb.vlaanderen.be" # choose the correct endpoint
      DCR_LANDING_ZONE_DATABASE: "virtuoso" # for the initial sync, we go directly to virtuoso
      DCR_REMAPPING_DATABASE: "virtuoso" # for the initial sync, we go directly to virtuoso
      DCR_DISABLE_DELTA_INGEST: "false"
      DCR_DISABLE_INITIAL_SYNC: "false"
```
Then:
```
drc up -d migrations
drc up -d database op-public-consumer
# Wait until success of the previous step
drc up -d update-bestuurseenheid-mock-login
# Wait until it boots, before running the next command. You can also wait the cron-job kicks in.
drc exec update-bestuurseenheid-mock-login curl -X POST http://localhost/heal-mock-logins
# Takes about 20 min with prod data
```
Then, update `docker-compose.override.yml` to:
```
  op-public-consumer:
    environment:
      DCR_SYNC_BASE_URL: "https://organisaties.abb.vlaanderen.be" # choose the correct endpoint
      DCR_LANDING_ZONE_DATABASE: "database"
      DCR_REMAPPING_DATABASE: "database"
      DCR_DISABLE_DELTA_INGEST: "false"
      DCR_DISABLE_INITIAL_SYNC: "false"
```

```
drc up -d #(or the usual procedure if you want to avoid error-emails)
```
## 1.105.3 (2024-11-13)
### Toezicht
 - Update URI form "Aangewezen Burgemeester" [DL-6298]
### Deploy notes
```
drc restart migrations berichtencentrum-sync-with-kalliope; drc up -d enrich-submission
```
## 1.105.2 (2024-11-08)

### Toezicht

- Adjusted the export filter to exclude two more type from being exported to Toezicht **(DL-6234)**:
    * Besluit over budget(wijziging) eredienstbestuur
    * Besluit over meerjarenplan(aanpassing) eredienstbestuur

### Deploy notes

Restart the `export-submissions` service:

    drc restart export-submissions

Nothing else special to do. Exporting happens at regular time intervals.

## 1.105.1 (2024-11-05)
### General
#### Frontend
 - `v0.97.4` (DL-6228): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0974-2024-11-04

### Deploy notes
- remove any overrides from the docker-compose.override.yml file
- run `drc up -d loket`

## 1.105.0 (2024-10-24)
### LMB
 - cut-over to LMB: see DL-6144.
### Toezicht
  - Bump enrich-submission-service [DL-6245]: add KBO number for erediensten codelist
### Deploy notes
#### LMB public
In `docker-compose.override.yml`:
```yaml
  lmb-public-ldes-client:
    environment:
      LDES_BASE: "https://mandatenbeheer.lblod.info/streams/ldes/public/" # Adapt endpoint in function of environment.
      FIRST_PAGE: "https://mandatenbeheer.lblod.info/streams/ldes/public/1"
      BYPASS_MU_AUTH: "true"
```

```sh
drc down;

# flushing data first
# Please make sure the correct config file is used for the virtuoso, or it might just get stuck
cd scripts/purge-lmb-data/
drc -f docker-compose.script.yml up -d # check logs until finishes
drc -f docker-compose.script.yml exec virtuoso isql-v
exec('checkpoint');
exit;
drc -f docker-compose.script.yml down
cd -
drc up -d virtuoso # wait for proper startup of virtuoso
drc up -d database
drc up -d lmb-public-ldes-client # Wait until success

# Here comment out all delta-rules in (config/delta/rules.js) except the ones going to:
#  - delta-producer-publication-graph-maintainer
#  - delta-producer-dump-file-publisher
drc up -d database virtuoso deltanotifier resource delta-producer-background-jobs-initiator delta-producer-publication-graph-maintainer publication-triplestore delta-producer-dump-file-publisher
drc exec delta-producer-background-jobs-initiator curl -X DELETE http://localhost/mandatarissen/healing-jobs
drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/mandatarissen/healing-jobs # wait until success of the TASK (not the job)
drc logs -ft --tail=200 delta-producer-publication-graph-maintainer
drc exec delta-producer-background-jobs-initiator curl -X DELETE http://localhost/mandatarissen/healing-jobs
drc exec publication-triplestore isql-v
exec('checkpoint');
exit;
drc exec delta-producer-background-jobs-initiator curl -X DELETE http://localhost/mandatarissen/dump-publication-graph-jobs
drc exec delta-producer-background-jobs-initiator curl -X POST http://localhost/mandatarissen/dump-publication-graph-jobs # wait until success of the TASK (not the job)
drc logs -ft --tail=200 delta-producer-publication-graph-maintainer
drc exec delta-producer-background-jobs-initiator curl -X DELETE http://localhost/mandatarissen/dump-publication-graph-jobs

# The service does not like it when all rules start up at once from scratch.
# Comment out the publication graph maintainer `deltanotifier` rule after checkout:
#  - delta-producer-publication-graph-maintainer
drc restart deltanotifier
```

After that, ensure `docker-compose.override.yml`:
```yaml
  lmb-public-ldes-client:
    environment:
      LDES_BASE: "https://mandatenbeheer.lblod.info/streams/ldes/public/" # Adapt endpoint in function of environment.
      FIRST_PAGE: "https://mandatenbeheer.lblod.info/streams/ldes/public/1"
      BYPASS_MU_AUTH: "false"
```

Set the following env vars in `docker-compose.override.yml`:
```
  loket:
    environment:
      EMBER_MANDATENBEHEER: "false" # This disables the Loket mandatenbeheer tile
      EMBER_MANDATENBEHEER_EXTERNAL_URL: "https://mandatenbeheer.lokaalbestuur.vlaanderen.be"
```

```
drc up -d
```

#### LMB private
In `docker-compose.override.yml`:
```yaml
  lmb-private-ldes-client:
    environment:
      LDES_BASE: "https://mandatenbeheer.lblod.info/streams/ldes/abb/" # Adapt endpoint in function of environment.
      FIRST_PAGE: "https://mandatenbeheer.lblod.info/streams/ldes/abb/1"
      BATCH_SIZE: "500"
      EXTRA_HEADERS: '{"Authorization": "Basic encodedString"}'
```
```
drc up -d lmb-private-ldes-client
```

#### frontend
Ensure the environment variables are correctly set. See https://github.com/lblod/frontend-loket/pull/408

## 1.104.5 (2024-10-22)
### General
 - Bump `export-submissions`.
 - Only filter tasks related to `export-submissions`.
 - Run migration to fix task/job that are stuck in a failed state.
  - The migration will run directly on the production server.
### Deploy Notes
#### Manual commands
 - Set `EXPORT_CRON_PATTERN` manually to trigger the export for the first time and observe the logs.
 - If export is successful, update `EXPORT_CRON_PATTERN` to `"0 0 21 * * *"` so that exports are triggered automatically starting from the next day.
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc up -d export-submissions && drc logs -ft --tail=200 export-submissions`
 - `drc exec export-submissions curl -X POST http://localhost/export-tasks`
 - If export finishes successfully: `touch -d "2 hours ago" data/export/submissions/xxx.ttl` where `xxx.ttl` is the latest export file.
## 1.104.4 (2024-10-16)
### General
 - Bump export-submissions (DL-6233)
 - Preprocess dates in toezicht export configuration to lessen load on the database (DL-6241)
 - Fix bug in the toezicht export configuration for `submissionDocument` types
### Deploy Notes
#### Manual commands
 - Set `EXPORT_CRON_PATTERN` manually to trigger the export for the first time and observe the logs.
 - If export is successful, update `EXPORT_CRON_PATTERN` to a reasonable value so that exports are triggered automatically starting from the next day.
#### Docker Commands
 - `drc up -d export-submissions`
## 1.104.3 (2024-10-15)
### General
 - Bump export-submissions (DL-6233)
 - Transform toezicht export configuration (DL-6241)
### Deploy Notes
#### Manual commands
 - Set `EXPORT_CRON_PATTERN` manually to trigger the export for the first time and observe the logs.
 - If export is successful, update `EXPORT_CRON_PATTERN` to a reasonable value so that exports are triggered automatically starting from the next day.
#### Docker Commands
 - `drc up -d export-submissions`
## 1.104.2 (2024-09-20)
### General
 - Fix submissions not flagged for export (DL-6182)
### Deploy Notes
#### Docker Commands
 - `drc up -d prepare-submissions-for-export`
#### Manual commands
 - see script Readme in https://github.com/lblod/app-digitaal-loket/pull/599
## 1.104.1 (2024-09-10)
### General
 - Fix failed emails report. (DL-6091)
 - Add cleanup job to routinely move failed emails from the failbox to the outbox. (DL-6091)
### Deploy Notes
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart report-generation resource cache`
 - `drc exec dbcleanup curl -X POST "http://localhost/disableCronJobs" && drc logs -ft --tail=200 dbcleanup`
 - `drc exec dbcleanup curl -X POST "http://localhost/cleanup" && drc logs -ft --tail=200 dbcleanup`
## 1.104.0 (2024-09-05)
### General
#### Frontend
 - `v0.97.0` (DL-6046, DL-6088): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0970-2024-09-05
### Deploy Notes
#### Docker Commands
 - Note: see https://github.com/lblod/frontend-loket/pull/408 for the necessary feature flags
## 1.103.3 (2024-09-02)
### General
 - Fix migrations that removes duplicate URI for IBEG. (DL-5770)
### Deploy Notes
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache`
## 1.103.2 (2024-09-02)
### General
 - Remove duplicate URI for IBEG. (DL-5770)
### Deploy Notes
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache`

## 1.103.1 (2024-08-27)
  - Fix consumer mapping issue [DL-6152]
## 1.103.0 (2024-08-23)
 - updated consumer [DL-5911]
 - update producer [OP-3372]
### deploy notes
#### For the new consumer into account
- Note: the application will be down for a while.
- Ensure application goes down: `drc down`
- Ensure in `docker-compose.override.yml` (on prod)
  ```
  loket:
    image: lblod/frontend-maintenance:0.1.0
    # (...)
   update-bestuurseenheid-mock-login:
     entrypoint: ["echo", "Service disabled to ensure re-sync OP works propery"]
   op-public-consumer:
    environment:
      DCR_SYNC_BASE_URL: "https://organisaties.abb.vlaanderen.be"
      DCR_DISABLE_INITIAL_SYNC: "false"
      DCR_DISABLE_DELTA_INGEST: "false"
      DCR_LANDING_ZONE_DATABASE: "virtuoso" # for the initial sync, we go directly to virtuoso
      DCR_REMAPPING_DATABASE: "virtuoso" # for the initial sync, we go directly to virtuoso
  ```
- `drc up -d migrations loket`
  - That might take a while.
- `drc up -d --remove-orphans `
- Wait until the consumer is finished.
- Enable the frontend, submissions-consumer and update-bestuurseenheid-mock-login
- Ensure op-public-consumer in `docker-compose.override.yml` is syncing with database again
- So the final `docker-compose.override.yml` will look like
  ```
  loket:
    # image: lblod/frontend-maintenance:0.1.0 #comment out the maintenance page
    # (...)
   op-public-consumer:
    environment:
      DCR_SYNC_BASE_URL: "https://organisaties.abb.vlaanderen.be"
      DCR_DISABLE_INITIAL_SYNC: "false"
      DCR_DISABLE_DELTA_INGEST: "false"
  ```
#### remaining bits of deploy
  - ``drc up -d`
## 1.102.1 (2024-08-22)
### General
 - Adjust download/berichtencentrum url warning cleanup job. (DL-6140)
 - Add cleanup job to remove authentication data. (DL-6077)
### Deploy Notes
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache`
 - `drc restart dbcleanup && drc logs -ft --tail=200 dbcleanup`
## 1.102.0 (2024-08-19)
### General
 - Bump `db-cleanup-service` to `v0.5.0`. (DL-5601)
 - Add old error/job cleanup jobs. (DL-5612) (DL-5613)
 - Fix an issue with the job deletion flow in `frontend-dashboard`. (DL-5905)
### Deploy Notes
#### Docker Commands
 - `drc down`
 - `drc up -d virtuoso && drc logs -ft --tail=200 virtuoso`
   - Make sure `virtuoso` is online.
 - `drc up -d migrations && drc logs -ft --tail=200 migrations`
   - Inspect `migrations` logs for any abnormal exit codes, which may indicate an unexpected timeout due to the heavy queries.
 - `drc up -d && drc logs -ft --tail=200 dbcleanup`
   - At service startup, cleanup jobs will be automatically scheduled. You should see an output similar to this: `Job with ID x and title y has been scheduled.`

## 1.101.1 (2024-08-07)
### General
 - Add missing bestuurseenheden [DL-5722]
### Deploy Notes
#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache`
## 1.101.0 (2024-08-05)
### General
 - Add open proces huis session role for all organizations [DL-5816]
 - Bumped delta-producer-publication-graph-maintainer.
 - Fixed failed emails report. [DL-6044]
 - Link Toezichthoudende Provincie Antwerpen to "Orthodoxe Parochie Heilige Sophrony de Athoniet" [DL-6014]
#### Frontend
 - `v0.96.0` (DL-4540, DL-4069, DL-6053): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0960-2024-08-05
 - `v0.95.0` (DL-6042, DL-6050): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0950-2024-07-11
 - `v0.94.1` (DGS-316): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0941-2024-06-25
 - `v0.94.0` (DL-5816, DGS-161): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0940-2024-06-19
#### Inzendingen voor toezicht
 - Enable manual cross referencing [DL-5903] [DL-5865] [DL-5868] [DL-5869] [DL-5870] [DL-5867] [DL-5874].
### Deploy Notes
#### general note
On production, remove the delta-producer-publication-graph-maintainer image in the docker-compose.override.yml.
#### docker-compose.override.yml
##### worship-decisions-cross-reference
Ensure the environment variables are correctly set for `worship-decisions-cross-reference`, e.g. :
```
worship-decisions-cross-reference:
  environment;
    WORSHIP_DECISIONS_BASE_URL: "https://databankerediensten.lokaalbestuur.vlaanderen.be/search/submissions/"
```
The following links;
- DEV: "https://dev.databankerediensten.lokaalbestuur.lblod.info/search/submissions/"
- QA: "https://databankerediensten.lokaalbestuur.lblod.info/search/submissions/"
- PROD: "https://databankerediensten.lokaalbestuur.vlaanderen.be/search/submissions/"

#### Docker Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart report-generation resource cache`
 - `drc up -d loket`
## 1.100.2 (2024-07-16)
### General
  - [DL-6049] Add missing organizations that are present in OP and Kalliope but not in Loket.
### Deploy Notes
  - `drc restart migrations && drc logs -ft --tail=200 migrations`
  - `drc restart resource cache`

Make sure to change `MAX_MESSAGE_AGE` from `2` to `30` for `berichtencentrum-sync-with-kalliope` in `docker-compose.override.yml`:
  - `drc up -d berichtencentrum-sync-with-kalliope`

Once the logs have indicated a successful resync, restore the value of `MAX_MESSAGE_AGE` from `30` back to `2`:
  - `drc up -d berichtencentrum-sync-with-kalliope`
## 1.100.1 (2024-07-03)
### Berichtencentrum
  - [DL-6020] Fix an issue where the configured email would revert to the old value after updating it
### Deploy Notes
  - `drc restart migrations resource cache`
## 1.100.0 (2024-06-14)
### Fixes
- Bump delta-producer-publication-graph-maintainer [DL-4527] and related [OP-3151]
- Bump `vendor-data-distribution` for healing, needed for [DL-5925]. Already been deployed via overrides in `docker-compose.override.yml`. Please remove the image override there.
### Toezicht
- DL-5856: ensure some type of submissions are not exported to `app-toezicht-abb`
  - See also: DL-5922
### Subsidy
- DGS-298: update lokaal bestuurlijk talent subsidy enddate
### Deploy Notes
- `drc up -d delta-producer-publication-graph-maintainer export-submissions; drc restart deltanotifier migrations cache resource; drc up -d`
- Remove the image override for service `vendor-data-distribution` in `docker-compose.override.yml`
## 1.99.1 (2024-05-31)
### General
  - Hotfix: update lokaal bestuurlijk talen deadline
## 1.99.0 (2024-05-31)
### Reports
  - Add new report `recentEmailsInFailbox` which tracks failed emails (DL-5943)
### Deploy Notes
  - `drc restart migrations report-generation`
## 1.98.2 (2024-05-29)
  - Fix custom info label field in forms LEKP-rapport - Melding correctie authentieke bron and LEKP-rapport - Toelichting Lokaal Bestuur (DL-5934)
### Deploy Notes
  - `drc up -d enrich-submission; drc restart migrations resource cache`
## 1.98.1 (2024-05-27)
### Fixes
 - Bump `worship-positions-graph-dispatcher-service-loket` to fix missing data in some organisations (DL-5823). This new version is better at dispatching data with its entire hierarchical model. For this, a migration needs to run to completion and this service then needs to be restarted. You can `drc up -d` it at the end of the deploy. This is included in the commands below.
### Commands
 - `drc restart migrations && drc logs -ft --tail=200 migrations` (wait for these to complete)
 - `drc up -d dispatcher-worship-mandates`
## 1.98.0 (2024-05-16)
#### Frontend
 - `v0.93.1` (DL-5888): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0931-2024-05-06
 - `v0.93.0` (DL-5849): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0930-2024-05-02
### General
 - Consolidation worship-sensitive delta-producer (DL-5588)
 - Bump automatic submission service (no jira reference)
   - See: https://github.com/lblod/automatic-submission-service/commit/7e938c07cd9434986dbd0010843b704a5ae7302f
 - Adjust reports `Toezicht module: Meldingen`, `Eredienst mandatarissen` and `Message report with provenance` (DL-5836) (DL-5815)
 - User impersonation for admin users (DL-5757)
 - Update forms
  - Adjust LEKP rapport Klimaattafels (DL-5832)
  - Add new LEKP rapport Wijkverbeteringscontract (DL-5829)
#### Fixes
 - Fix reports with too many quotes around fields in the data. (DL-5811)
 - Bump `deltanotifier` (DL-5684)
### Deploy Notes
#### Consolidation Worship-Sensitive Delta-Producer
##### Edit `config/delta-producer/background-jobs-initiator/config.override.json`
 - Copy `worship-services-sensitive` config from `config/delta-producer/background-jobs-initiator/config.json` to the override file.
 - Change `"startInitialSync"` from `false` to `true`.
##### Edit `config/delta-producer/publication-graph-maintainer/config.override.json`
 - Copy `worship-services-sensitive` config from `config/delta-producer/publication-graph-maintainer/config.json` to the override file.
 - Add `"key": "<producer_key>"` at the end of each stream's config; check `docker-compose.override.yml` for the value of that key.
##### Don't Forget!
The API broke in the dispatcher, which makes sense because there was an error. But of course, we have to be careful; the consumers might depend on it.
Luckily, it's very likely we can access the consumers, so we'll have to go on tour and update the paths where they connect to.
###### app-worship-organizations, app-organization-portal
On PROD, QA, and DEV, in `docker-compose.override.yml` change
  `DCR_SYNC_LOGIN_ENDPOINT: 'https://loket.lokaalbestuur.vlaanderen.be/sync/worship-services-sensitive-deltas/login'`
  to
  `DCR_SYNC_LOGIN_ENDPOINT: 'https://loket.lokaalbestuur.vlaanderen.be/sync/worship-services-sensitive/login'`.
##### Frontend
 - Remove the image override. v0.91.3 is currently deployed but the same fix is part of v0.93.1 so we can safely remove it.
##### Controle environment
We no longer need this environment since we now have the admin role and impersonation feature. We can remove the controle environments from both QA and PROD.
- Remove the "controle" service from `docker-compose.override.yml`
- The DNS configuration for the following domains is no longer needed so ask Aad to remove it once the change is deployed to production:
  - **controle.lblod.info**
  - **qa.controle.lblod.info**

> The PROD environment has more controle-* prefixed services, but we can't remove those yet since they are used by the `vendor-management` and `dashboard` services as well.

The standard `docker-compose.yml` config seems in accordance with what is provided by the dispatcher. Remember Loket exposed two flavors of paths, one for the files and one for the login.
#### Docker Commands
 - `drc up -d --remove-orphans deltanotifier automatic-submission loket enrich-submission`
 - `drc restart report-generation`
 - `drc restart delta-producer-publication-graph-maintainer`
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache database dispatcher identifier`
## 1.97.2 (2024-05-02)
### General
 - bump-berichtencentrum (DL-5775)
### Deploy notes
`drc up -d berichtencentrum-email-notification`
## 1.97.1 (2024-04-30)
### Subsidies
 - Update Lekp 1.0 (2021 - 2024) opvolgmoment 2024 deadline (DGS-238)
### General
#### Fixes
  - Update predicates to export for `melding:FormData` (in context of DL-5738)
### Deploy notes
 - `drc restart delta-producer-publication-graph-maintainer`
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart resource cache`
## 1.97.0 (2024-04-12)
### General
#### Fixes
 - Bump `berichtencentrum-email-notification` service, which fixes the general problem where no emails about messages get sent. (DL-5775)
    - > Note: It will already be deployed on production (`docker-compose.override.yml`) before this release gets deployed.
 - Bump `adressenregister-fuzzy-search-service` to `v0.8.0` (DL-5822)
 - Add logging config for the `dispatcher-worship-mandates` service (DL-5818)
#### New Organizations
 - Add a new politiezone: `PZ Aalter/Maldegem: Aalter en Maldegem` (DL-5730)
 - Add a new OCMW vereniging: `Ter Lembeek` (DL-5739)
### Subsidies
 - Add new 'Lokaal Bestuurlijk Talent' subsidy (DGS-184)
### Deploy Notes
  - Remove the pinned image of `lblod/berichtencentrum-email-notification-service:0.4.1` in `docker-compose.override.yml`
#### Docker Commands
 - `drc up -d adressenregister dispatcher-worship-mandates loket`
 - `drc restart migrations && drc logs -ft --tail=200 migrations`
 - `drc restart subsidy-applications-management`
 - `drc restart resource cache`
## 1.96.0 (2024-03-25)
### Reports
 - Changed Report on Berichten: increased history to 12 months, changed column order and attachments are formatted with their filename. (DL-5696)
### General
#### Backend
 - Bump `berichtencentrum-sync-with-kalliope` to `v0.20.0` (DL-5629, DL-5748)
 - Bump `berichtencentrum-email-notification-service` to `v0.4.0` (DL-5629, DL-5748)
 - Bump `loket-report-generation-service` to `v0.8.2` (DL-5696)
 - Add deltas support for vendor management data (DL-5667)
   - Adds `vendor-management` as a new delta-stream
 - Add a new "Virus scan" report (DL-5618)
### Deploy Notes
 - Remove **berichtencentrum-sync-with-kalliope** `v0.20.0-rc.1` image from `docker-compose.override.yml` on QA
 - Restart the `report-generation` service to pick up the new report config
#### Delta Producer Config Changes for `publication-graph-maintainer` and `background-jobs-initiator`
##### Edit `config/delta-producer/background-jobs-initiator/config.json`
 - Change `"startInitialSync"` from `false` to `true` for `vendor-management`.
 - Change `"disableDumpFileCreation"` from `true` to `false` for `vendor-management`.
##### Edit `config/delta-producer/publication-graph-maintainer/config.json`
 - Add `"key": "<producer_key>"` for the new `vendor-management` delta stream.
#### Docker Commands
 - `drc up -d virus-scanner berichtencentrum-sync-with-kalliope berichtencentrum-email-notification report-generation`
 - `drc restart migrations dispatcher deltanotifier delta-producer-background-jobs-initiator delta-producer-publication-graph-maintainer delta-producer-dump-file-publisher jobs-controller report-generation`
## 1.95.0 (2024-03-21)
### Toezicht
 - Adjust/Add new forms and new codelists (DL-5669 - DL-5625 - DL-5643 - DL-5646 - DL-5665 - DL-5670) : See full changes on https://github.com/lblod/app-digitaal-loket/pull/528
### Subsidies
 - Add Fietssubsidie types via extractor (DGS-94)
 - Add LEKP 1.0 (2021) types via extractor (DGS-107)
 - Add slaapplekken subsidy types via extractor (DGS-165)
 - Add Nooddorpen subsidy types via extractor (DGS-166)
 - Update LEKP 1.0 (2021) deadlines (DGS-167)
 - Update LEKP 2.0 deadlines (DGS-168)
 - Update LEKP 2.1 deadlines (DGS-169)
### General
#### Frontend
 - `v0.91.1` (DL-5751): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0911-2024-03-13
 - `v0.91.0` (DL-5735): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0910-2024-03-12
#### Backend
 - Bump `migrations` to `v0.9.0`
 - Bump `mocklogin` to `v0.4.0` (DL-5709)
 - Bump `vendor-data-distribution-service` to `v1.3.3` (DL-5683)
 - Bump `enrich-submission` to `v1.11.0` (DL-5646 & DL-5670)
 - Bump `prepare-submissions-for-export` to `v0.9.0` (DL-5643 - DL-5646 - DL-5670)
### Deploy Notes
 - Remove the frontend `v0.90.3` image override from `docker-compose.override.yml`
 - update the controle image to `v0.91.1-controle` in the `docker-compose.override.yml` file
 - Bump the `mocklogin` image in `docker-compose.override.yml` to `lblod/mock-login-service:0.4.0`
#### Docker Commands
 - `drc up -d loket controle migrations mocklogin vendor-data-distribution enrich-submission prepare-submissions-for-export`
 - `drc restart migrations`
 - `drc restart subsidy-applications-management delta-producer-publication-graph-maintainer-subsidies resource cache`
## 1.94.0 (2024-02-19)
### Subsidies
 - Add new stadsvernieuwing - conceptsubsidie || Oproep 2024 reeks (DGS-154)
### General
#### Frontend
 - Bump frontend to `v0.90.2` (DL-5537, DL-5686): https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0902-2024-02-19
#### Backend
 - Consolidate `mandatarissen` delta flow (DL-5585, DL-5586)
 - Consolidate `leidinggevenden` delta flow (DL-5582, DL-5583)
 - Move `delta-producer-dump-file-publisher` publication graph endpoint from `virtuoso` to `publication-triplestore` (DL-5584)
 - Bump `delta-producer-publication-graph-maintainer` (DL-5584)
 - Added virus-scanner service (DL-5553)
 - Bump `dispatcher-worship-mandates` service to v1.4.0 to use vendor provance for dispatching harvested data. This hopefully resolves some of the issues where organisations could see data that they did not publish themselves. (DL-5567, DL-5568, DL-5569)
 - Add migration to remove all previously harvested data. Harvesting needs to be completely restarted.
### Toezicht
 - Add a future date warning validation to the "Datum zitting" fields (DL-5624)
### Deploy Notes
#### Config Delta Mandatarissen & Leidinggevenden
##### Edit `config/delta-producer/background-jobs-initiator/config.json`
 - Change `"startInitialSync"` from `false` to `true`.
##### Edit `config/delta-producer/publication-graph-maintainer/config.json`
 - Add `"key": "<producer_key>"` at the end of each stream's config; check `docker-compose.override.yml` for the value of that key.
##### Edit `docker-compose.override.yml`
 - Remove the specific entries from `docker-compose.override.yml` for:
   - `delta-producer-background-jobs-initiator-mandatarissen`
   - `delta-producer-background-jobs-initiator-leidinggevenden`
   - `delta-producer-publication-graph-maintainer-mandatarissen`
   - `delta-producer-publication-graph-maintainer-leidinggevenden`
#### Move `dump-file-publisher` data to `publication-triplestore`
 - Follow the steps in [this guide](https://github.com/Riadabd/dump-and-import-publication-graphs)
#### Worship services consumer and dispatcher
 - The harvesting for the worship services needs to be completely restarted. It could be helpful to disable the `app-lblod-harvester-worship` stack (or its `identifier` service) while performing these steps, so that new jobs are not started while trying to remove data from old jobs.
   - Make sure the latest migrations are finished, more specifically: `20240131174900-flush-harvested-data.sparql`
   - Make sure the graphs `http://eredienst-mandatarissen-consumer/temp-inserts`, `http://eredienst-mandatarissen-consumer/temp-deletes` and `http://eredienst-mandatarissen-consumer/temp-discards` are empty. If not, please execute a simple query to do so.
   - Flush sync jobs from the consumer with its API:
```
 drc exec eredienst-mandatarissen-consumer bash
 # curl -X POST http://localhost/flush
   {...warning output, continue...}
```
   - OPTIONAL: You can remove (all) historical consumer files from disc on the path `data/files/consumer-files/eredienst-mandatarissen/`. Files are structured in folders based on the date.
   - Inspect the logs of the `eredienst-mandatarissen-consumer` to see that the flush job was successful and that the periodic consumer job is running (every minute(?)).
#### Controle
 - Update the version of the controle image in the docker-compose.override.yml file
#### Docker commands
 - `drc up -d --remove-orphans`
 - `drc restart migrations dispatcher deltanotifier delta-producer-background-jobs-initiator delta-producer-publication-graph-maintainer delta-producer-dump-file-publisher`
 - `drc restart resource cache`
## 1.93.1 (2024-02-16)
### General
#### Frontend
 - Bump frontend to `v0.89.2` (DL-5537)
   - Fixes issue with `contact` and `verenigingen` module cards not showing when logging through ACM.
#### Backend
 - Fix `contact` and `verenigingen` session roles for `mock-login` users (which includes controle) (DL-5537).
### Deploy Notes
#### Controle
 - Update the version of the controle image in `docker-compose.override.yml`
#### Docker Commands
 - `drc up -d loket controle`
 - `drc restart migrations`
 - `drc restart resource cache`
## 1.93.0 (2024-01-23)
### General
### Backend
 - Add mock-login session roles for `contact` and `verenigingen` apps (DL-5599)
 - Bump `berichtencentrum-sync-with-kalliope` to `v0.18.0` (DL-5560)
 - Replace wrong kbo-number with the correct one for s-Lim (DL-5609)
### Frontend
 - Bump frontend to `v0.89.0`
   - Add `contact` and `verenigingen` module cards with external links (DL-5537, DL-5538)
   - Move subsidy warning to bottom of the page (DGS-111)
### Deploy Notes
#### Frontend
 - Add the relevant external URLs (QA or PROD) to `docker-compose.override.yml` under the `environment` section of `loket`; the URLs can be found in DL-5537 and DL-5538:
   - `EMBER_CONTACT_URL: "{{URL}}"`
   - `EMBER_VERENIGINGEN_URL: "{{URL}}"`
#### Docker Commands
 - `drc up -d loket berichtencentrum-sync-with-kalliope`
 - `drc restart migrations`
 - `drc restart resource cache`
## 1.92.0 (2024-01-17)
### General
#### Backend
 - bump resource to `semtech/mu-cl-resources:feature-differently-stable-luckless`
   - Fixes: Error 500 in some rare cases when fetching submissions
 - bump `berichtencentrum-sync-with-kalliope` to fix last message regression
 - Remove `delta-producer-background-jobs-initiator-worship-submissions` from `docker-compose.yml`
 - Remove `delta-producer-publication-graph-maintainer-worship-submissions` from `docker-compose.yml`
 - Consolidate the above into `delta-producer-background-jobs-initiator` and `delta-producer-publication-graph-maintainer`
#### Frontend
 - Bump frontend to `v0.88.3`
  - Fixes: Text clipping on `Nationaliteit` placeholder in `Mandatenbeheer` for worship services
  - Fixes: preview links in the "Toezicht" module
### toezicht
- Update forms
    - New forms LEKP Collectieve Energiebesparende Renovatie, Fietspaden, Sloopbeleidsplan
    - New forms Niet-bindend advies op statuten and Niet-bindend advies op oprichting
    - Change form LEKP Melding correctie authentieke bron, removed field "type correctie"
    - Bump enrich-submission v1.8.0
### subsidies
- Extend deadline nooddorpen
- Extend deadline oekraine slaapplekken
- Update lekp 2.1 and 2.0 opvolgmoment titles

### Deploy notes
#### Config: docker-compose.override.yml
 - Remove line `image: semtech/mu-cl-resources:feature-differently-stable-luckless` from `docker-compose.override.yml` on production.
 - Remove line `image: lblod/berichtencentrum-sync-with-kalliope-service:0.17.2-rc.1` from `docker-compose.override.yml` on production.
 - We improved on the queries a lot, they should be light enough to work
   through mu-auth, but if not, add the following config in
   `docker-compose.override.yml` to connect to Virtuoso directly:
  ```
  vendor-data-distribution:
    environment:
      SPARQL_ENDPOINT_COPY_OPERATIONS: "http://virtuoso:8890/sparql"
  ```
#### Config Delta Worship Submissions
##### Edit `config/delta-producer/background-jobs-initiator/config.json`
 - Change `"startInitialSync"` from `false` to `true`.
##### Edit `config/delta-producer/publication-graph-maintainer/config.json`
 - Add `"key": "<producer_key>"` at the end of each stream's config; check `docker-compose.override.yml` for the value of that key.
##### Edit `docker-compose.override.yml`
 - Remove the specific entries for `delta-producer-background-jobs-initiator-worship-submissions` and `delta-producer-publication-graph-maintainer-worship-submissions` from `docker-compose.override.yml`.
#### docker commando
 - `drc up -d --remove-orphans; drc restart migrations resource cache dispatcher deltanotifier delta-producer-background-jobs-initiator delta-producer-publication-graph-maintainer`
## 1.91.1 (2023-12-11)
 - Fix s-limburg and a2gb start dates
## 1.91.0 (2023-12-09)
### Subsidies
 - update active step for LEKP 1.0 to new opvolgmoment 2024 step for all consumptions
## 1.90.0 (2023-12-08)
### General
 - add LEKP 1.0 - 2022 || opvolgmoment 2024 step
 - fix berichtencentrum-sync-with-kalliope service to work better VDDS
## 1.89.1 (2023-12-07)
### General
  - hotfix: improve migration speed
## 1.89.0 (2023-12-06)
### General
 - Delta-dump-file producer tweaks for mandatarissen/leidinggevenden
 - Maintenance of persons-sensitive deltas
 - Reports: vendors/consumers and Loket.
 - Added mockuser: Zorgband Leie en Schelde
### Submissions
 - Added RO submissions for export: [471](https://github.com/lblod/app-digitaal-loket/pull/471)
 - Adjust form 'Goedkeuringsbesluit budget(wijziging)' (Gemeente and Provincie)
### Subsidies
 - Producer config update
### LPDC
- Remove all LPDC code, data, reports and old migration files
### Berichtencentrum
- Added berichten-centrum integration, which entails:
  - Added `berichten-melding-service`. This service allows vendors to reports
    messages, and imports them into the Berichtencentrum module.
  - Added config for `vendor-data-distribution-service`: in its newer version,
    the config now uses type, trigger, path, remove and copy properties to select
    and copy data to the vendor graphs. These changes where needed to integrate
    with the `berichten-melding-service`.
  - Added a new job for the `job-controller-service` for the Berichten Melding.
  - Added dispatcher path for the `berichten-melding-service`.
  - Added error emails for `berichten-melding-service` and
    `vendor-data-distribution-service`.
  - Added `delta-notifier`, `mu-authorization` config.
  - A Message now also has a `creator`. This is used to trigger the
    `vendor-data-distribution-serivce`.
  - Added a reports on Messages and Conversations of the past 6 months. This is
    almost a dump of the entities and can be used to compare between
  - Added migrations to copy Messages and Conversations to Vendor Graphs for
    Vendor API such that vendors can access that data through their authorised
    SPARQL client. **NOTE: these migrations can take a long time to run!**
  - New Loket frontend: adding creator to messages and other various improvements
    to conversations and messages in Berichtencentrum.
### Deploy Instructions
#### LPDC
A lot of data has to be removed, so it has to be backed up first and docker
images have to be cleaned:
- Back up the database before any service(s) is(are) restarted
- Remove cronjobs for LPDC related services from the server
- `drc restart migrations` to run the new migrations and remove LPDC data
- `drc up --remove-orphans` to remove orphaned docker images
#### Persons-sensitive-consumer
For persons-sensitive maintenance **don't forget to add `"key": "<producer_key>"` in `config/delta-producer/publication-graph-maintainer/config.json `of persons-sensitive** then `drc up -d --remove-orphans`
#### Berichtencentrum
Run the following query on the stack with sufficient privileges **after all
migrations have run**. This does not have to go through mu-auth. **Make sure to
set the real hostname of the running stack in place of `<lokethostname>`
below.**

```sparql
PREFIX sch:     <http://schema.org/>
PREFIX nie:     <http://www.semanticdesktop.org/ontologies/2007/01/19/nie#>
PREFIX nfo:     <http://www.semanticdesktop.org/ontologies/2007/03/22/nfo#>
PREFIX besluit: <http://data.vlaanderen.be/ns/besluit#>
PREFIX account: <http://mu.semte.ch/vocabularies/account/>
PREFIX core:    <http://mu.semte.ch/vocabularies/core/>

INSERT {
  GRAPH ?vendorGraph {
    ?attachment nie:url ?attachmentDownloadLink .
  }
}
WHERE {
  GRAPH ?vendorGraph {
    ?message
      a sch:Message ;
      nie:hasPart ?attachment .
    ?attachment
      a nfo:FileDataObject ;
      core:uuid ?attachmentUUID .

    BIND (CONCAT("https://<lokethostname>.be/files/", ?attachmentUUID, "/download") AS ?attachmentDownloadLink)
  }
  FILTER(regex(STR(?vendorGraph), "http://mu.semte.ch/graphs/vendors/*", "i"))
}
```

## 1.88.1 (2023-11-22)
### Subsidies
- extend ukraine deadlines and update oproep
### Deploy Instructions
```
drc restart migrations
drc restart resource cache
```

## 1.88.0 (2023-10-31)
### general
- update virtuoso
### Deploy instructions
- see: https://github.com/lblod/app-digitaal-loket/pull/426
## 1.87.0 (2023-10-20
)
### general
- bump cache graph maintainer
- final version berichtencentrum-sync-with-kalliope
### inzendingen
- update time window of export: start from 01-09-2023 now
### subsidies
- make attachments availible over deltas
- fix login endpoint for delta-consumer
### Deploy instructions
Note: the deploy instructions assume we come from 1.85.0. So you might restart a bit too much. But that's okay.
```
drc restart virtuoso publication-triplestore
```
```
drc restart export-submissions berichtencentrum-sync-with-kalliope delta-producer-publication-graph-maintainer-subsidies delta-producer-publication-graph-maintainer-worship-submissions dispatcher migrations report-generation resource enrich-submission validate-submission cache; drc up -d
```
## 1.86.0 (2023-10-17)
- update forms
- add status to worship mandates producer
### Deploy notes
- drc restart migrations berichtencentrum-sync-with-kalliope delta-producer-publication-graph-maintainer-ws-sensitive ; drc up -d prepare-submissions-for-export-service
## 1.85.3 (2023-10-19)
### General
 - Bump multiple delta-related services
 - Tweak virtuoso and publication datastore to account for bigger datasets
### Submissions
 - prepare migration to export besluitenlijsten politiezones
 - bump prepare-submission-for-export to have live streaming politiezones
### Deploy instructions
```
drc restart virtuoso publication-triplestore migrations; drc up -d
```
## 1.85.2 (2023-10-16)
### Erediensten
- fix reports: extra fixes, plus added extra info for bedienaren.
## 1.85.1 (2023-10-13)
### General
- bump report-generation
### Erediensten
- fix reports: improved code and removed bugs
## 1.85.0 (2023-09-22)
### General
- Add an environment variable to the frontend that can be used to display a "global system notification" to the users
- Bump identifier
### Erediensten
- Bumped version berichtencentrum with kalliope, to have less data coming through
- Bump report generation; better character escape
- Improved mandatarissen-report

### Deploy instructions
Automatic submission as very hot fix in docker-compose.override.yml. Remove this.
If a maintenance message needs to be displayed, uncomment the environment variable in the docker-compose.override.yml file and edit the message.
```
drc up -d loket controle automatic-submission berichtencentrum-sync-with-kalliope report-generation identifier
```
## 1.84.3 (2023-09-22)
- added ag2b
## 1.84.2 (2023-09-21)
- besluitenlijst politiezone
- new producers, because much data
-
### Deploy instructions
In your docker-compose.override.yml
- Ensure delta-producer-background-jobs-initiator-submissions is renamed to delta-producer-background-jobs-initiator
- Ensure delta-producer-publication-graph-maintainer-submissions is renamed to delta-producer-publication-graph-maintainer

In file config/delta-producer/background-jobs-initiator/config.json ensure `"startInitialSync": false` is set to `"startInitialSync": true,`
In file config/delta-producer/publication-graph-maintainer/config.json ensure
```
# ...
"key": "the key in the docker-compose override previously"
```
Then
```
drc up -d --remove-orphans; drc -r restart dispatcher deltanotifier migrations
```

## 1.84.1 (2023-09-01)
  - Startdate lekp 1 & 2 set to august 31 (past)
## 1.84.0 (2023-08-31)
### general
- various improvements automatic-submissoin
  - bugfixes, cleanup
  - feature: delete submission
### subsidies
- VGC added for Stadsvernieuwing - thematische subsidie
### Deploy instructions
```
drc up -d; drc restart migrations resource cache subsidy-applications-management database dispatcher
```
## 1.83.4 (2023-08-29)
### LPDC
  - bump ldes-consumer
### Deploy instructions
```
drc up -d lpdc-ldes-consumer
```
## 1.83.3 (2023-08-25)
### General
  - Add autonoom gemeentebedrijf mercator APB Kappelen
### Deploy instructions
```
drc up -d migrations
```
and trigger the `update-bestuurseenheid-mock-login` service.
## 1.83.2 (2023-08-23)
### LPDC
  - cleanup `&nbsp` from `dct:description`
## 1.83.1 (2023-08-08)
  - add uuids to subsidy producer export config
## 1.83.0 (2023-07-25)
### General
  - added AGB berlaar bestuurseenheid
### Worship services
  - setup worship consumer to harvest from vendor
  - added reports to report on harvested information
### personeelsbeheer
  - added IFIC personeel
###  subsidies
  - moved deadlines LEKP subsidies
### Deploy instructions
```
drc restart migrations resource cache deltanotifier; drc up -d
```
## 1.82.5 (2023-07-19)
### LPDC
  - bump frontend (fixing issue archived vs revision in the UI)
### Deploy instructions
  - `drc up -d loket` to fetch the new version
## 1.82.4 (2023-07-19)
### LPDC
  - bump `lpdc-management-service` to v0.24.4
### Deploy instructions
  - `drc up -d lpdc-management` to fetch the new version
## 1.82.3 (2023-07-19)
### LPDC
  - bump `lpdc-management-service` to v0.24.3
### Deploy instructions
  - `drc up -d lpdc-management` to fetch the new version
## 1.82.2 (2023-07-19)
### Leidinggevenden
  - Update config so correct predicate for postal code is exported
### Deploy instructions
```
drc restart delta-producer-publication-graph-maintainer-leidinggevenden
```
## 1.82.1 (2023-07-18)
### LPDC
  - bump `lpdc-management-service` to v0.24.2
### Deploy instructions
  - `drc up -d lpdc-management` to fetch the new version
## 1.82.0 (2023-06-30)
### General
  - Frontend [v0.80.0 - v0.84.0](https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0840-2023-06-22)
  - bump `berichtencentrum-email-notification-service`
  - bump `mu-resource and mu-auth`
### Inzending voor toezicht
  - Only toezichthoudende betrokkenheid should be shown (hence bump enrich-submission)
  - Update besluit handhaven form label to Besluit handhaven na ontvangst schorsingsbesluit
  - Update semantic form to include a new custom alert component in the Besluit handhaven na ontvangst schorsingsbesluit form
### Erediensten
  - flush, rerun op sync migrations to fix typeBetrokkenheid
### Subsidies
  - Add two new external subsidies (Hoppinpunten and Haltes)
### LPDC
  - Add "nieuw" and "toegevoegd" labels and filters to concepts
  - Add support for concept archiving
### deploy instructions
#### Virtuoso update
  - stop the stack: `drc stop`
  - start the "maintenance" frontend?
  - start the virtuoso container: `drc start virtuoso`
  - create a new checkpoint so the transaction log is cleared:
      - enter the isql-v environment: `drc exec virtuoso isql-v`
      - create a checkpoint: `exec('checkpoint');`
      - exit the isql-v environment: `exit;`
  - stop the virtuoso service
  - make a backup of the data/db folder in case something goes wrong and we need to downgrade again `cp -r data/db some-backup-folder`
  - remove the transaction log file: `rm data/db/virtuoso.trx`
  - `drc up -d virtuoso` to update to the new image
  - check the logs to see if nothing strange happened
#### Other
- Follow the steps to re-sync data from OP
- `drc restart migrations` and check if they ran successfully
- `drc restart cache resource database dispatcher subsidy-applications-management report-generation enrich-submission; drc up -d`
## 1.81.1 (2023-05-18)
### Inzending voor toezicht
  - bump import submission: centrale besturen should also be able to provide normal attachements.
### deploy instructions
```
drc up -d
```
## 1.81.0 (2023-05-18)
### General
  - Frontend [v0.79.3](https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0793-2023-05-04)
  - Bump adressenregister services
  - Frontend vendor access management: allows setting read-only
### Subsidies
  - Add new thematische stadsvernieuwing subsidie
  - Add LEKP 2.1 Indienen Pact report
### LPDC
  - Remove the English requirement for text fields when publication channel "YourEurope" is not chosen
### deploy instructions
  - update the `-prod` and `-controle` frontend images to the correct version
  -
    ```
    drc restart migrations
    ```
    Check the migrations were ok.
    ```
    drc restart cache resource database subsidy-applications-management report-generation; drc up -d
    ```
### Extra notes
 - The bump of mu-resource and mu-auth (i.e. the performance improvement) has been postponed dueu to new bugs.
## 1.80.3 (2023-05-17)
### Inzending voor toezicht
  - hotfix: vendor-data-distrbution-service breaking data.
  - Historical data for vendor-api is availible now.
### deploy instructions
```
drc up -d; drc restart migrations
```
## 1.80.2 (2023-05-16)
### General
  - add new bestuurseenheid (`Politiezone Rivierenland`)
## 1.80.1 (2023-05-10)
### general
  - Added vendor API
### deploy instructions
```
drc restart database dispatcher deltanotifier; drc up -d
```
## 1.80.0 (2023-04-30)
### general
  - Frontend [v0.78.0 & v0.79.0](https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0790-2023-04-24)
  - data: remove redundant person URIs for rotselaar councillor
  - Frontend-vendor access management (note: this is bundled in a release, it was already 'hot'-deployed)
  - Improve Readme
  - Increased virtuoso memory for default deploys
### Inzending voor toezicht
 - remove Advies samenvoeging for Gemeente
 - remove Verslag lokale betrokkenheid for Gemeente and Provincie
 - A bit of a performance tweak to diminish the load import/export submissins from loket to toezicht abb
 - Fix bug automatic-submission (i.e. jobs not consistently failed weh download failed)
### LPDC
  - make the "uitvoerende overheid" an optional field
  - fix the creation of empty public service instances for some users
  - Add more organization types (Gemeenten, OCMW, Autonoom Provinciebedrijf, Autonoom Gemeentebedrijf, etc.) to the "Uitvoerende overheid" and "Bevoegde Overheid" fields
  - "YourEurope categorien" is now required if "YourEurope" is selected for "Publicatiekanalen"
### Subsidies
  -  [#389](https://github.com/lblod/app-digitaal-loket/pull/389) Change date and title for subsidie opknapwerken slaapplekken oekraine
  - new "Stadsvernieuwing fase 2" subsidy
  - Update deadlines Opknapwerken slaapplekken Oekraïne subsidy
  - Increase max body size `subsidy-applications-management`
### deploy instructions

  - update the `controle` image to `lblod/frontend-loket:0.79.0-controle` (renamed from lblod/frontend-loket:x.x.x-batch-edit)
  - Remove the image from ` image: lblod/frontend-vendor-access-management:0.7.0` from `docker-compose.override.yml`
```
  drc restart migrations cache resource dispatcher subsidy-applications-management enrich-submission export-submissions; drc up -d
```
## 1.79.2 (2023-04-27)
### Subsidy
  - Hotfix: "relevante bijlages" field in the Stadsvernieuwing - Projectsubsidie (Fase 1) and Stadsvernieuwing - Conceptsubsidie subsidies should be optional
### deploy instructions
```
  drc restart subsidy-applications-management
```
## 1.79.1 (2023-04-25)
### Toezicht
  - Added document 'afwijking principes regiovorming'.
### deploy instructions
```
  drc restart migrtions; drc up -d
```
### ⚠️notes
This is a replay from hotfix `1.78.5` which has accidently started and released from the wrong tag.
## 1.79.0 (2023-04-06)
### General
 - Added mock-login creator on new bestuurseenheid
### Worship
 - Consume data from Organisations portal: Erediensten
### deploy instructions
 - Make backup of virutoso
 - Run migrations first
 - `drc up -d`
 - Wait until the stack starts properly
 - Start the intial sync

## 1.78.5 (2023-04-24)
### Toezicht
  - Added document 'afwijking principes regiovorming'.
### deploy instructions
```
  drc restart migrations; drc up -d
```
## 1.78.4 (2023-04-04)
### Toezicht
#### backend
  - hotfix: submission filters have been changed to reduce load on system
## 1.78.3 (2023-03-30)
### General
  - added report links accross organisations
### Inzendingen voor toezicht
  - Remove list of submission to be sent to Kalliope
### deploy instructions
```
drc restart berichtencentrum-sync-with-kalliope report-generation
```
## 1.78.2 (2023-03-29)
### Sync with kalliope
  - hotfix: removed unused uri to reduce warnings
## 1.78.1 (2023-03-24)
### Worship
  - worship submissions: share publication date
     - deploy notes: `drc restart delta-producer-publication-graph-maintainer-worship-submissions`
## 1.78.0 (2023-03-23)
  - Frontend [v0.77.0 & v0.77.1](https://github.com/lblod/frontend-loket/blob/development/CHANGELOG.md#v0771-2023-03-22)
  - Vendor management frontend v0.6.0:
    - Hopefully fix a data issue by changing the way we persist changes
    - UX/UI improvements
    - General maintenance
### LPDC
  - maintain the creation order of listings in the semantic forms
### Migrations
  - updated kbo number for st andries in antwerp
## 1.77.9 (2023-03-15)
### Worship
  - fix relationship provincies and Kathedralen
## 1.77.8 (2023-03-03)
### General
  - migration to avoid obsolete failed urls will trigger a warning

## 1.77.7 (2023-03-03)
### General
  - update report a little 'hanging submissions'
### Inzendingen voor toezicht
  - Download url service robustness
  - Download url warning service
## 1.77.6 (2023-03-02)
### General
  - extra report for non-sent submission
### LPDC
  - bump lpdc-ldes-consumer
## 1.77.5 (2023-02-27)
  - Add LEKP 1.0 Opvolgmoment report
## 1.77.4 (2023-02-24)
  - Update deadline opvolgmoment LEKP 1.0 subsidy
## 1.77.3 (2023-02-16)
### migrations
  - Add a new subsidy-measure: Stadsvernieuwing - conceptsubsidie
### LPDC
  - Add dditional description field to lpdc forms
## 1.77.2 (2023-02-16)
### Worship services
  - Add representatieve organen to Vanden Broele
### General
 - Improved date entry UX by using a date input field instead of a date picker
### LPDC
 - Update to the new v2 editor
## 1.77.1 (2023-02-10)
### Worship services
  - Fix automatic submissions for religiopoint
## 1.77.0 (2023-02-08)
### General
  - Show a message about the self-registration option in ACM/IDM
  - Set up Plausible analytics
### LPDC
  - Implement the basic "review status notification" system
### Worship services
  - read only modules if the data is managed by an external vendor
  - add info messages so users know which positions they need to add
  - Remove Mandaat 'Bestuurslid van Eredienst'
### Inzendingen voor toezicht
  - Fixing issues 'Rechtspositieregeling' APB
### Subsidies
  - Stadsvernieuwing
## 1.76.4 (2023-07-02)
### Berichtencentrum
  - fix config issue
## 1.76.3 (2023-06-02)
### LPDC
  - re-publish public services with wrong language predicate
## 1.76.2 (2023-02-02)
### Toezicht
#### backend
  - hotfix cronPattern for toezicht, submission reports are now daily at 22:30
## 1.76.1 (2022-01-26)
### Toezicht
#### frontend
  - Fix the problem where the app freezes when selecting the "Belastingsreglement" option in the "Type reglement/verordening" field
## 1.76.0 (2022-01-26)
### General
#### frontend
  - modules to connect to external applications
  - bug birth date-picker
  - various improvements in semantic forms shared components
  - helpdesk link in person module
#### backend
  - Various maintenance operations, both data and code
  - Automatic submissions: migration to cogs:Jobs model, trackable submissions in the dashboard (if logged as bestuurseenheid through mock-login)
  - Various mock-login updates
  - Removal of the person reconcilation service
### Erediensten
#### inzendingen voor toezicht
  - Added besluit handhaven
  - Added Representatieve organen
  - Added forms Representatieve organen
  - Updated forms: meerjarenplanwijziging, advies budgetwijzing, advies jaarrekenig for Eredienstbestuur.
    - Extra selectbox component to link URI bestuureenheid of the advies.
  - Update publication logic for forms eredienst forms
  - Updates sync with kalliope
#### eredienst mandatarissen
  - perparation of read-only mode
  - permanent alert
  - address outside of flanders
#### eredienst bedienaren
  - perparation of read-only mode
  - address outside of flanders
#### data and data sharing
  - Added delta producer stream for eredienst-mandatarissen and bedienaren
  - Added Vandenbroele as vendor of RO's
### LPDC
 - textual updates
 - Prefill the "Authority" fields for blank service instances
 - Add support for fetching form data for conceptual public services (preparation for basic change notification feature)
 - Ensure language is correctly set in the database. (Will re-publish this information)
### Subsidies
 - open up nooddorpen and opknapwerk again
## 1.75.4 (2022-01-19)
### data migrations
- Some attachements were broken due to Kalliope, fixing these.
## 1.75.3 (2022-01-05)
### data migrations
- Remove: Bestuurslid van het bestuur van de eredienst
## 1.75.2 (2022-01-03)
### vendors
- vandenbroele was missing some centrale besturen.
## 1.75.1 (2022-12-20)
### submissions
 - Due to various issues after a batch sent in prod of automatic submission, we removed them to try again
## 1.75.0 (2022-12-16)
### Subsidies
 - fix buggy table Fietssubsidies
 - migration to skip optional step of climate subsidy 1 callup 2021
## 1.74.3 (2022-12-12)
### hofix
#### IPDC
  - Fixing required fields missing for PublicServices
  - Update publication, to compensation validation issues for nested required fields
## 1.74.2 (2022-12-06)
### hofix
#### IPDC
  - To prepare the export to ipdc, we remove the publication flag.
## 1.74.1 (2022-11-29)
### hofix
- attempt to fix load issues
## 1.74.0 (2022-11-29)
### lpdc
- allow multiple websites for procedure
- mandatory executing authority
- update code list:
  - remove rechtenverkenner vloket
  - limit doelgroep values + migrate existing
- fixes publish service: push back ipdc
### submissions
- updated LEKP forms: klimaattafels
### worship services
- several UI improvements eredienstmandaten & bedienaren
### data
- remove duplicate person Nijlen
- added betrokken lokale besturen
### chore
- fix file data model: `dct:created`
- update file service
- update dashboard
- deltanotifier files organisation
- update dumpfile producer: clean up old dumpes
## 1.73.0 (2022-10-27)
- bump file share service
- alignment identifiers for eredienstbesturen to enable ACM/IDM login
- Kerfabriek Vredegem
## 1.72.0 (2022-10-27)
- evolutions frontend loket eredienst-mandatarissen
- evolutions frontend loket eredienst-bedienaren
- producers worship submission
- upgrade prepare-submission-for-export: more fine grained rules
- lpdc evolutions: various bugfixes, re-publish flow and fixing publication issues
- fix unsaved address publications
- new vendor
- update vendor with 100+ bestuurseenheden
- various data fixes
- updated lpdc repor
- updated bestuursorganen erediensten
## 1.71.3 (2022-10-20)
- fix report fietssubsidies
## 1.71.2 (2022-10-19)
- fix an issue with the website field (LPDC)
## 1.71.1 (2022-10-18)
- fix an issue in the vendor-management app which prevented users from giving access rights to certain administrative units
## 1.71.0 (2022-10-17)
- adjust deadlines fietssubsidies
- update reports
## 1.70.1 (2022-10-12)
- hotfix climate subsidies: make sure old forms still render.
- hotfix status fietssubsidies: make sure status is set correctly
## 1.70.0 (2022-10-11)
- LEPK forms added
- Eredienst positions corrections
- Eredienst bestuursorganen corrections
- update fietssubsidie-reports
- less reports IPDC per day
## 1.69.1 (2022-10-06)
- lpdc-management ingests new organisations via IPDC
- typo in forms
## 1.69.0 (2022-10-03)
- Release LPDC-module (both fronted and backend)
- Backend maintenance:
   - bump mu-auth
   - bump publication graph maintainer
- Update data erediensten
  - codelists OP
  - link person and nationality
## 1.68.6 (2022-09-27)
- propgate persons first or last names to all the graphs it belongs to
## 1.68.5 (2022-09-27)
- update bicycle subsidy deadline
## 1.68.4 (2022-09-26)
- added e-inclusion report
## 1.68.3 (2022-09-16)
- fix files graph persons sensitive
## 1.68.2 (2022-09-15)
- fix bestuursperiodeselector
## 1.68.1 (2022-09-13)
- bump download url service (to fix issues basic-auth issues for automatic-submission)
## 1.68.0 (2022-09-05)
### subsidies
- climate subsidies
- e-inclusion subsidies
### lpdc
- API + data + backend services
### erediensten
- API + data
### frontend
- erediensten mandatees (hidden feature flag)
- lpdc (hidden feature flag)
- various maintenance updates
### various
- upgrade identifier
- bump publication graph maintainers
## 1.67.0 (2022-08-05)
- update sync with kalliope: make sure timezone data is taken into account
- subsidy climate 1.0: adaptations
- subsidy Oekraïne: nooddorpen
- subsidy Oekraïne: nooddorpen
- maintenance docker-compose.dev.yml
- mandaten module: rangorde fix
- update automatic-submission related services: CBE should be able to send data
## 1.66.0 (2022-07-11)
- climate-subsidies: call 2
  - Pre-fill data.
  - Reporting
- Cleanup double uuids personen and related
- Frontend: new version semantic forms
- Bugfix berichtencentrum-sync-with-kalliope-service
  - correct dates zitting
- new bestuurseenheid: OCMW De Wijngaard
## 1.65.2 (2022-06-26)
- vandenbroele as erediensten
## 1.65.1 (2022-06-25)
- fix data issue double person
- deactivate plan samenleven subsidy
## 1.65.0 (2022-06-16)
- Frontend updates: incremental updates/bugfixes and new components
- Prepare subsidies Oekraine (temporarily offline)
- Subsidy-applications-management service: new JS template
- Forms erediensten
- Klimaatsubsidies oproep 2
- GZG oproep 6 + 7 and reports
- GZG oproep 6 + 7 extra pick-list entries
- plan samenleven: update deadline
- Bicycle subsidies: AGB should be able to fetch these
## 1.64.4 (2022-04-26)
- hotfix: change subsidy gzg deadline + codelists
## 1.64.3 (2022-04-26)
- hotfix: show reports in concept for noodopvang
- hotfix: change deadline plan samenleven
- hotfix: fix/workaround performance persons sensitive
## 1.64.2 (2022-04-26)
 - bumped identifier
## 1.64.1 (2022-04-25)
 - tweaking cronjob setting
## 1.64.0 (2022-04-19)
### :rocket: Enhancement
 - subsidies plan samenleven deltas
 - subsidies plan samenleven
 - subsidies plan samenleven report
 - person-sensitive data deltas
### :bug: Bug Fix
 - BBCDR fix files list
### :house: Internal
 - refactor a bit authorization of deltas
 - lots of improvements in ember-submission-form-fields: deduplication, bugfixes, new components
## 1.63.0 (2022-03-31)
### :house: Internal
  - simplified producers: remove json-diff-file-producers (since provided by other services)
#### subsidies
  - update deadline climate/oproep-1/opvolgmoment
  - added plan samenleven
## 1.62.0 (2022-03-25)
#### subsidies
  - Update bike subsidy: added extra file upload fields
  - extend filtering beschikbare subsidiemaatregelen: not all types of eenheden can now submit for all subsidies
  - update labeling climate subsidy
### :house: Internal
  - huge frontend maintenance: removal of webuniversum dependencies, update ember and other maintenance
  - update publication graph maintainer (some fixes/improvements)
## 1.61.0 (2022-03-10)
#### erediensten
  - adding new bestuurseenheden
#### subsidies
  - New GZG Oproep 5 reeks + report
## 1.60.1 (2022-03-07)
### :house: Internal
  - update export submissions config, to include missing besluitenlijsten
## 1.60.0 (2022-03-01)
### :house: Internal
  - update export submissions config, to include missing besluitenlijsten
## 1.59.1 (2022-03-01)
### :house: Internal
  - update publicaiton graph maintainer config
## 1.59.0 (2022-02-25)
### :house: Internal
 - Improved reports MAR-code
 - clean up database for obsolete information
 - Introduce config file berichtencentrum sync with kalliope
### :rocket: Enhancement
- New inzendingen voor toezicht:
  - Collective notie van wantrouwen
  - Code goed bestuur
  - Overzicht presentiegelden
  - Voorstellen in verband saneringsplan
## 1.58.7 (2022-02-11)
### :house: Internal
- cleanup double subsidy bierbeek climate
## 1.58.6 (2022-02-11)
### :rocket: Enhancement
- extend deadline gzg subisdy oproep 4
## 1.58.5 (2022-02-11)
### :memo: Reports
- **[NEW]** Toezicht module:
  - Produces two CSVs in the dashboard:
    - Meldingen
    - Geuploade bestanden
- **[DEPRECATED]** Submissions
### :rocket: Enhancement
- Bumped publication-graph-maintainer to latest
## 1.58.4 (2022-02-08)
### :busts_in_silhouette: Gebruikers
- **[NEW]** OCMW vereniging: Welzijnsvereniging Ter Nethe
- **[NEW]** OCMW vereniging: De Zilveren Zwaan
## 1.58.3 (2022-02-4)
### :memo: Reports
- Submission reports now include a column for publication-date
## 1.58.2 (2022-02-4)
- Fix authorization rule for subsidies: didn't have access to the files
## 1.58.1 (2022-01-27)
- Extend the period of subsidy GzG - callup 4
## 1.58.0 (2022-01-25)
### :house: Internal
 - Re-organise migration files
 - Update performance of delta-publication flow for submissions (a separate triple store has been introduced)
### :rocket: Enhancement
 - Included forms vastelling gemeentelijk beleidskader
## 1.57.3 (2022-01-23)
### :house: Internal
 - Update file service to deal with performance issues of files deletion residing in multiple graphs
## 1.57.2 (2022-01-21)
### :house: Internal
 - fixed missing migration: move attachments of manually created submissions
## 1.57.1 (2022-01-21)
### :house: Internal
 - disable the internal mandaten report, because performance concerns
## 1.57.0 (2022-01-21)
### :house: Internal
 - move files to org-graphs: migrations and update corresponding services to handle new location
 - subsidy-applications-managenent: improve and simplify code tailored-data
### :rocket: Enhancement
- new bestuurseenheid: Politie Deinze-Zulte-Lievegem
#### subsidies
- Noodopvang Kerst 2012:
  - 7 new series forms
  - reports
- Fietsinfrastructuur: new step + reports
- Reports GzG operoep 3 and 4

## 1.56.0 (2021-12-23)
### :rocket: Enhancement
- Update report contactracing: added nazomer.

## 1.55.0 (2021-12-23)
### :rocket: Enhancement
- New report GZG: oproep 2
- Update report contactracing: KBO-number

## 1.54.0 (2021-12-21)
### :rocket: Enhancement
- Create publication producer: this will make sure submissions can be consumed by app-public-decisions
- Improve file-download-service: allow file type guessing if none is provided. (mainly to tackle VGC case)

### :house: Internal
- Validate-submission: less agressive rescheduling of remote-dataobjects, when submitting.
- Bump mu-java-script-template in multiple services, as to handle edge cases for nasty URL's
- General performance improvements on the passing of delta's by using mu-scope-ids.
- Bump all producers

## 1.53.0 (2021-12-06)
### :rocket: Enhancement
- Subsidies: improve behaviour of delete button. Don't allow delete when submitting, saving or transition to next step.
- Subsidies: GzG oproep 4
- Upgrade virtuoso version to tenforce/virtuoso:1.3.2-virtuoso7.2.5.1

### :house: Internal
- Remove export leidinggevenden and mandaten, as these are covered by delta-producers
- Remove logging to app-http-logger on export-submissions. To decrease load.
- Bump automatic-submission, to have configurable endpoint to resolve json-ld endpoints.

## 1.52.0 (2021-11-11)

### :rocket: Enhancement
- Report GzG: include concept status
- General improvement reports: make less assumptions, so potential issues with forms become more visible.
- Update submissions report to show bestuursorgaan + performance improvement
- Update GzG oproep 3: deadline

## 1.51.0 (2021-11-10)

### :rocket: Enhancement
- GzG oproep 2 and 3
- Oproep contact tracing 'nazomer'

## 1.50.3 (2021-11-04)

### :ambulance: Hotfix
- Deleted a message in the berichtencentrum that wasn't intended for this bestuurseenheid

## 1.50.2 (2021-10-29)

### :ambulance: Hotfix
- Moved Climate subsidy-consumptions one step back per request of users, accidental submission by user

## 1.50.1 (2021-10-26)

### :ambulance: Hotfix
- Moved 2 Climate subsidy-consumptions one step back per request of users, accidental submission by users

## 1.50.0 (2021-10-25)

### :house: Internal
- Update email adresses for automatic submission
- Update delta-producer-report-generator to use error notifications

### :rocket: Enhancement
- GzG report subsidies
- Force status for mandataris

## 1.49.3 (2021-10-21)

### :ambulance: Hotfix
- Moved 2 bike subsidy-consumption one step back per request of a user, accidental submission by user

## 1.49.2 (2021-10-19)

### :ambulance: Hotfix
- Moved subsidy-consumption one step back per request of a user, accidental submission by user
- Removed identical subsidy-consumptions per request of a user

### :house: Internal
- Moved up submission-date for Climate Subsidy's Proposal to 2022-10-31

## 1.49.1 (2021-10-15)

### :bug: Bug Fix
- subsidy-application-flow-management-service: Wrong branch was released, new branch for new release
- Migrations to correct subsidies which have been harmed

## 1.49.0 (2021-10-14)

### :house: Internal
- introduce alert service to get more error notifications
- improve some subsidy reports
- automatic submission service should give us alerts

### :bug: Bug Fix
- subsidy-application-flow-management-service: uncaught error
- subsidy-application-management-service: return correct http error when inconsistent state

### :rocket: Enhancement
- Introduce super SSN request
- Improve attachmenet fetching: not only text/html should be fixed
- authentication for download-url

## 1.48.4 (2021-10-08)

### :house: Internal
- change deadline subsidy

## 1.48.3 (2021-10-08)

### :house: Internal
- unblock accidentally submitted form

## 1.48.2 (2021-09-28)

### :bug: Bug Fix
- prepared Loket to reconcile user.

## 1.48.1 (2021-09-27)

### :rocket: Enhancement
- sync-with-kalliope-service: improve error handling: added gracefully handling of non-connection type of errors.
- Fietssubsidies: Improve validation on table fietssubsidies: make sure some fields cannot be left empty

### :bug: Bug Fix
- escape helpers for sparqlEscape URI: don't escape `'`
- Fietssubsidies don't show empty table on transition to next step

## 1.48.0 (2021-09-16)

### :rocket: Enhancement
 - Adjustments GZG
 - Report for fietssubsidies
 - Download URL: consistent handling of file download streams
 - update deadline fietssubsidie

### :bug: Bug Fix
 - ACM/IDM: switch betuurseeneid needed updated after breaking changes ember-acm-idm
 - Fix empty susbsidy form: DL-3028

## 1.47.1 (2021-09-10)

### :bug: Bug Fix
 - step 2 fietssubsidies, some edge cases were not fixed in the activation of step 2.

## 1.47.0 (2021-09-03)

### :house: Internal
 - bumped frontend
 - addedd CHANGELOG.md

### :bug: Bug Fix
 - step 2 fietssubsidies should take over data from step 1 in all cases

### :rocket: Enhancement
 - harvesting attachtments in automatic submission flow
