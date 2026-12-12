# EUDR lot evidence for a downstream operator, trader or small primary producer

Call `trade.eudr(transaction, as_of, known_at)` in Python or `trade_eudr(transaction, as_of, known_at)` in R. The rule version is the Regulation (EU) 2023/1115 consolidation of 18 September 2026. Transactions dated later illustrate this version under unchanged legislation. `as_of` is the commercial action date. `known_at` is the extraction cutoff. Supply `market_at` and `review_at` as UTC instants to the second for the Article 4a and 5 profiles. The market instant must fall on `as_of`. Dated findings carry an ID, a Boolean value, valid_from and known_from. Optional valid_to and known_to are exclusive. Retired evidence requires a current replacement. Evidence of an event after the review instant cannot satisfy an earlier decision. The phase changes from `before` to `after` at the market instant. A same-day declaration received at noon cannot clear an 11 a.m. placement.

The function returns a calculation record. Its status records the finding for the submitted evidence. Inspect `value.failed`, `value.missing` and `value.evidence_ids`. An explicit violated condition gives BLOCK. Missing evidence gives UNDETERMINED. Contradictory chronology, duplicate identifiers within a list or invalid numeric inputs give ERROR. PASS covers this role-specific transaction assessment. The caller supplies qualified CN classification, undertaking size and membership of the chain, field evidence and dated public records. The package performs no official filing, notification or legal determination.

Supply a qualified CN8 and dated product findings to compute Annex I coverage. The product guide includes the historical printed-books rule, species and waste restrictions, the 2027 product starts, and an example for returnable pallets. [Annex I product coverage](EUDR_ANNEX.md)

## Market role and date

Use `operator` for first placement or export, with `special_primary=true` to assess the separate simplified declaration. `downstream_operator` places or exports a product made using covered relevant inputs under Article 2(15b). `trader` makes goods available in commerce. Their actions are `place` or `export`, and `supply`, respectively. The role and the relevant inputs to the transaction must have been established from actual activities. An uncovered imported input can make the company an upstream operator. A corporate group can have several roles across different transactions. Date-qualified facts `annex_classification` and `lot_trace_complete` document the product scope and completeness of the incoming population.

The general date is 30 December 2026. For an Article 2(15) operator within Article 38(3), excluding EUTR Annex goods, it is 30 June 2027. Qualification at the 31 December 2024 cutoff is distinct from current SME status. The profile applies the Article 38(2) date to Article 5 roles and separately evaluates protection arising from a qualifying upstream operator's deferred date. Later dates for individual Annex I product entries can take precedence. Check the underlying first placing, production and scope facts for each lot. Pre-entry commodity production and transitional EU first placement are distinct conditions. Under Article 37(2)–(3), EUTR Annex timber harvested before 29 June 2023 has a separate regime. Its first placement from 31 December 2029 requires compliance with Article 3. The function refers such timber for a separate timber assessment, distinguishing that boundary when `first_placed_on` and the complete production period are provided.

## Article 5

Supply all incoming lot records as `incoming`, the identity and contact records in `suppliers` and `customers`, and a dated fact `customer_list_complete`. Direct consumption by private end users can legitimately leave the corporate customer list empty. Contact records contain a unique ID, commercial name, postal address, email, optional available website and time when the record was obtained. `web_available=true` with a missing address requests evidence. A contact can appear in both directions. The profile checks consistency of its name.

The direct supplier's role determines which incoming lots require a DDS reference or simplified declaration identifier. Store received strings in `references` with `references_obtained_at`. An empty list means the known-operator supplier supplied none. Omitting the list means the evidence is unknown. A supplier documented as a downstream operator or trader has no automatic duty to pass those numbers further. The FAQ permits the explicit value `not_known_as_operator` for an actor without knowledge that its direct supplier is an upstream operator. This represents the actor's actual knowledge. The method does not invent an upstream verification, require a verification number or link references to sales of outgoing goods. Current non-SMEs also supply `registration_id` and `registered_at` before the market action. Current medium enterprises count as SMEs for this requirement.

The returned `retention_until` is the fifth civil anniversary of the action. An action on 29 February 2028 gives 28 February 2033. Supply the documented archive end as `retained_through`; disposal earlier than that date fails. `authority_requests` optionally contains dated requests with a unique ID, `requested_at` and an externally verified `fulfilled` finding for production of records and assistance. An archive commitment says nothing about whether an actual request was fulfilled.

To claim the transitional treatment described in Commission Notice C/2026/3896 §3, supply a `transition` record on each affected incoming lot. Include `first_placed_on` for the upstream EU market action, `qualifies_small_at_2024_cutoff` for the actual upstream operator, `eutr_annex=false`, `proof_id`, `known_from` and `verified`. The latter records assessment of adequately conclusive and verifiable evidence, such as a dated customs and delivery record tied to that lot. Warehousing, production dates and purchase orders alone do not establish EU first placement. A date before 30 December 2026 qualifies under either upstream size. A date between the two start dates requires the original operator's size and establishment status. A placement exactly on its application date is regular. An unclaimed part is evaluated under regular Article 5. All proven transitional parts with complete scope give NOT_APPLICABLE to the regular obligations, with their proof IDs retained. Mixed goods return both lists and require Article 5 evidence for regular parts. Transition claims involving EUTR Annex timber receive individual review.

## Article 4a

A micro or small primary operator must meet Article 2(15a). Use `primary.size_basis` equal to `natural_person`, `micro_or_small`, or `commodity_portion` for an otherwise larger undertaking with demonstrated qualifying commodity-linked figures. A source must establish the status. The size thresholds under the applicable accounting law and group accounts are external inputs. Products must originate from the operator's own production in its low-risk country of establishment. Supply matching `establishment_country` and `production_country`, dated `size_qualification`, `self_produced` and `low_risk_country` evidence; the latter also contains the classified `country` and `source`. Use a source effective for that place and date. Set the source to 32025R1093 and supply the ISO alpha-2 country code to cross-check the low-risk assertion against the packaged benchmark.

One route submits a one-time declaration through the information system (`route=information_system`, `submitted_at`). The alternative uses a qualifying Union or Member State statutory register (`route=legal_database`, `database_id`, `legal_basis`, dated fact `database_annex_iii_complete`). Both profiles record the real `identifier` and `assigned_at`. For the database route Article 4a(4) specifically requires assignment before market entry. A declaration can cover recurring shipments. For each evaluated shipment supply its applicable declared product row and all production locations. A change to a declaration's contents is assessed against the actual version taken into account for the lot. There is no automatic annual refiling or universal annual expiry.

The declaration records the operator's name and postal address, production country, HS code, trade name, description, estimated annual quantity and the Annex III undertaking. `annex_iii_attestation` records acceptance of the statutory text. `enters_or_leaves_union` means external import or export. For these flows provide the operator's EORI, kilograms of net mass and, where required for the HS code, the supplementary unit and quantity. For domestic net mass provide the percentage estimate or deviation. Supported domestic alternatives are cubic metres or items. These units are the bounded unit profile. The declared address of every relevant plot, or of every relevant cattle establishment, may replace geolocation. A registered office or one plot in a mixed lot does not cover the others. Provide a country and address or geolocation per linked ID in `declaration.locations`. Geolocations use longitude, latitude, at least six decimal places, and a valid closed polygon where a point is insufficient. Antimeridian crossings receive external topology review.

Article 4a changes filing obligations. Document Article 9 information, own production, legality, deforestation-free origin, wood degradation where relevant, due diligence and negligible residual risk. `diligence_route=full` needs the dated `article_10_11_completed` fact. `simplified` needs `negligible_mixing_circumvention` under Article 13(1). The latter depends on assessed supply-chain complexity and risks of mixing or circumvention. At or after placement, associate each actual corporate customer with the assigned identifier through `reference_communications`, keyed by customer ID, with `identifier` and `sent_at`.

## Risk information and notifications

Use an explicit `risk_events` list, including an explicit empty list when there are no recorded events. Each record has an ID, `aware_at`, optional ingestion day `known_from` and one of `risk`, `noncompliance_information`, `substantiated`, or `confirmed_noncompliance`. Each classification is a documented input. A known confirmed failure before the transaction blocks the goods under Article 3. A non-SME downstream operator or trader that receives pre-market information indicating noncompliance must notify the competent authorities. A substantiated concern also requires evidence that due diligence was exercised and the outcome was negligible risk. Supply `verification={id, verified_at, due_diligence_exercised, negligible_risk}` before the action. For an Article 4a producer the profile also checks `article_10_assessment` and `article_11_mitigation` on a new risk verification. Under simplified due diligence, Article 13(2) additionally requires immediate communication to the competent authority.

When the risk becomes known after the market action, the notification duty extends to SMEs. For domestic supplies the recipients are the authorities of each affected market Member State (`market_states`) and the actual corporate customers. For an export the authority location is the exporting Member State before export and the producing Member State after export, from `export_state` and `production_member_state`. Supply two-letter ISO Member State codes (use GR for Greece). The current profile leaves international export cases without an identifiable competent production Member State for individual review. Notifications are unique by `to` within each event, using `authority:DE` or `customer:customer-id`, and contain a receipt ID, `sent_at` and a documented legal finding `immediate`. The function checks temporal sequence and the named targets. It applies no invented fixed number of hours to “immediately”. Unrecorded legal-notification evidence is distinct from an explicitly empty notification list.

## Primary sources and limitations

- [Regulation (EU) 2023/1115, consolidated 18 September 2026, Articles 2–5, 9–13, 37–38 and Annex III](https://eur-lex.europa.eu/eli/reg/2023/1115/2026-09-18/eng)
- [European Union membership used in this rule version](https://european-union.europa.eu/principles-countries-history/facts-and-figures-european-union_en)
- [Amending Regulation (EU) 2025/2650](https://eur-lex.europa.eu/eli/reg/2025/2650/oj/eng)
- [Commission Notice C/2026/3896, sections 2 and 3, 20 July 2026](https://eur-lex.europa.eu/eli/C/2026/3896/oj/eng)
- [European Commission EUDR FAQ, fifth iteration, questions 3.4–3.6 and 9](https://environment.ec.europa.eu/document/download/744919a7-8650-4850-89ad-a597268cd69e_en)
- [Implementing Regulation (EU) 2025/1093, country classification](https://eur-lex.europa.eu/eli/reg_impl/2025/1093/oj/eng)

Legal and evidentiary findings such as country risk, EORI validity, accepted classification, proof of timely notification and actual land use remain externally established for each transaction. This profile handles a single relevant commodity and a single declared HS product row. It does not derive legal group size, inspect remote registries or calculate national penalties.

## Reproducible inputs

Both examples use 29 February 2028 for `as_of` and `known_at` to illustrate the calendar boundary under the pinned legal text. The trader is the first recipient from a producer. The primary producer uses a statutory database with an assigned identifier. In both languages the expected status is PASS. The example facts and declarations are synthetic.

```json
{
  "trader": {
    "id": "L-013",
    "commodity": "coffee",
    "role": "trader",
    "eutr_annex": false,
    "annex_in_scope": true,
    "annex_applies_from": "2026-12-30",
    "produced_from": "2027-01-03",
    "market_at": "2028-02-29T13:00:00Z",
    "review_at": "2028-02-29T12:00:00Z",
    "action": "supply",
    "facts": {
      "annex_classification": {
        "id": "record-annex_classification",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "lot_trace_complete": {
        "id": "record-lot_trace_complete",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "customer_list_complete": {
        "id": "record-customer_list_complete",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      }
    },
    "risk_events": [],
    "is_sme": true,
    "incoming": [
      {
        "id": "in-2",
        "supplier_id": "farm",
        "references": [
          "DDS-27-1"
        ],
        "references_obtained_at": "2028-02-28T08:30:00Z"
      }
    ],
    "suppliers": [
      {
        "id": "farm",
        "role": "operator",
        "name": "Farm cooperative",
        "postal_address": "Producer street 18",
        "email": "grower@example.org",
        "obtained_at": "2028-02-28T08:30:00Z"
      }
    ],
    "customers": [],
    "market_states": [
      "DE"
    ],
    "retained_through": "2033-02-28"
  },
  "primary": {
    "id": "L-013",
    "commodity": "coffee",
    "role": "operator",
    "eutr_annex": false,
    "annex_in_scope": true,
    "annex_applies_from": "2026-12-30",
    "produced_from": "2027-01-03",
    "market_at": "2028-02-29T13:00:00Z",
    "review_at": "2028-02-29T12:00:00Z",
    "action": "place",
    "facts": {
      "annex_classification": {
        "id": "record-annex_classification",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "lot_trace_complete": {
        "id": "record-lot_trace_complete",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "customer_list_complete": {
        "id": "record-customer_list_complete",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "size_qualification": {
        "id": "record-size_qualification",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "self_produced": {
        "id": "record-self_produced",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "low_risk_country": {
        "id": "record-low_risk_country",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true,
        "source": "illustrative dated Article 29 assessment",
        "country": "PT"
      },
      "article9_information": {
        "id": "record-article9_information",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "due_diligence_completed": {
        "id": "record-due_diligence_completed",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "deforestation_free": {
        "id": "record-deforestation_free",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "legal_production": {
        "id": "record-legal_production",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "negligible_residual_risk": {
        "id": "record-negligible_residual_risk",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "negligible_mixing_circumvention": {
        "id": "record-negligible_mixing_circumvention",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      },
      "database_annex_iii_complete": {
        "id": "record-database_annex_iii_complete",
        "known_from": "2028-02-28",
        "valid_from": "2028-02-28",
        "value": true
      }
    },
    "risk_events": [],
    "qualifies_small_at_2024_cutoff": true,
    "special_primary": true,
    "required_plot_ids": [
      "East"
    ],
    "hs_code": "0901",
    "market_states": [
      "PT"
    ],
    "primary": {
      "size_basis": "natural_person",
      "diligence_route": "simplified",
      "establishment_country": "PT",
      "production_country": "PT",
      "enters_or_leaves_union": false,
      "declaration": {
        "identifier": "SD-017",
        "route": "legal_database",
        "database_id": "National-register-X",
        "legal_basis": "illustrative domestic-law register",
        "assigned_at": "2028-02-28T08:30:00Z",
        "name": "Test holding",
        "postal_address": "Holding office",
        "country": "PT",
        "annex_iii_attestation": true,
        "product": {
          "hs_code": "0901",
          "description": "Unroasted coffee",
          "trade_name": "Green coffee",
          "annual_quantity": "800",
          "unit": "kg",
          "deviation_percent": "6"
        },
        "locations": [
          {
            "id": "East",
            "postal_address": "East field, parcel E, island municipality",
            "country": "PT"
          }
        ]
      }
    }
  }
}
```

## Country benchmark

Use the transaction fields `assessment="country_benchmark"` and `country="BR"` with the usual as_of and known_at dates. This returns STANDARD for Brazil, LOW for Ghana (GH) and HIGH for Myanmar (MM) under the 2025/1093 snapshot. Unrecognised codes and dates before the instrument is available yield UNDETERMINED. The snapshot contains 194 explicitly classified jurisdictions. Low risk alone does not establish product compliance or qualify an operator for simplified diligence. Later transaction dates are projections under the supplied rule version. [Commission country classification](https://green-forum.ec.europa.eu/countries-and-partnerships/country-classification-list_en)
