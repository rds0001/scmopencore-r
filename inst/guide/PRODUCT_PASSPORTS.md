# Product passports for EU market decisions

Call `trade.product_restrictions(transaction, profile, as_of, known_at)` or `trade_product_restrictions(transaction, profile, as_of, known_at)` with profile kind `espr_passport` or `battery_passport`. The two profiles assess different legal triggers. The ESPR assessment needs an identified product-specific legal review. The battery profile implements the category, date and lifecycle rules in the Batteries Regulation. Run both separately where both instruments may matter for a product.

The existing rule envelope identifies the profile, version, source, legal scope, and validity and knowledge windows. Use ISO dates. Interval ends are exclusive. `as_of` is the commercial or lifecycle event date, and `known_at` is the evidence cutoff. The dedicated profiles require an EU market jurisdiction (`EU` or a two-letter Member State code), a product ID, a product group and one event. Use `place_on_market`, `put_into_service`, `resale`, `waste` or `recycled`. The transaction concerns one item, batch or model. Stable identifiers distinguish the marketed subject, the electronic passport record, the persistent product identifier, its data carrier and the responsible operator.

Inspect `status`, `value.failed`, `value.missing`, the cited `act_ids` and `evidence_ids`. Explicit adverse findings produce BLOCK. Missing evidence, temporal gaps and unresolved interactions give UNDETERMINED. NOT_APPLICABLE identifies a documented scope or date exclusion for this obligation. PASS concerns the supplied current evidence. The software operates offline. It neither fetches operational passports nor authenticates signatures, QR codes, declarations or registry submissions.

## Checking a supplied field schema

For `kind="passport"`, provide a `product_specific_act` identifier and a `required_fields` list. An optional `field_types` mapping assigns `string`, `integer`, `number` or `boolean` to individual required fields. The transaction supplies a `fields` mapping. A recorded zero or false satisfies presence. A missing mass is listed in `missing_fields`; a mass supplied as text for a numeric field appears in `invalid_fields`. The latter triggers a block even when a different required field is missing.

The result identifies `assessment_scope` as `passport_fields` for this check or `passport_obligations` for the two dedicated profiles. Overall product conformity remains `NOT_ASSESSED`.

## ESPR product-group rule

Regulation (EU) 2024/1781 empowers the Commission to set requirements in delegated acts. A broad product group or a future work plan alone cannot establish that a passport is required. Article 9 makes the obligation conditional on an applicable Article 4 act. An absent act list without a current legal scope review is incomplete evidence.

Supply `profile.scope_review` with its ID, source, target `product_group`, dates, conclusion and complete `act_ids`. A qualified negative review uses `no_applicable_act` with an explicit empty ID list. The code checks for contradictory current acts among the supplied records. An `act_identified` review lists every relevant act. Each `profile.acts` record identifies a version, source, `basis=ESPR_ARTICLE_4`, applicable product groups, effective date, knowledge window and separate `applies_from`. Supply the current applicable versions. Expired, unseen, unbound or unreviewed records cannot establish a product requirement. Future application dates can produce a documented pre-application outcome. The code checks simultaneous active obligations. An unresolved interaction with an exemption requires individual review.

An act with `effect=exemption` records a Commission Article 9(4) determination grounded in `technical_specifications_unavailable` or `equivalent_union_system`. Technical difficulty reported by a manufacturer is not a qualified legal exemption. An act with `effect=requires_passport` specifies the granularity, carriers, positions, field access labels and retention in days. These values come from the actual act and its applicable specifications. The synthetic acts in the worked examples illustrate input structure only.

The passport's level and subject ID must match the model, batch or item specified by the act. The physical carrier's type, location and linked persistent identifier must agree. Each required field has a data value and an access class. Signed or authenticated field evidence, pre-contract availability, appropriate access and update rights, security and source quality are qualified findings. For placing on the market the file must include evidence of the provider backup. Customer personal data require explicit consent. Replacement passports link to all original passports. The declared availability period covers the period in the act and at least the expected product lifetime. Record whole-day durations and an actual archive commitment `available_through`. Continuity includes the responsible operator's insolvency or closure under Article 11. The caller integrates relevant national or product-specific grace provisions into the act's dated scope.

Article 10(3) also covers a free electronic copy or link for dealers and online marketplaces. For actual requests supply `copy_requests` rows with a request ID, `received_on`, optional `provided_on`, and documented findings `free` and `prompt`. For an unfulfilled request set `open=true`. The fifth working day is counted from the day after receipt, omitting weekends and the holidays in the qualified `profile.calendar`. Supply the calendar's source, effective dates, knowledge dates, and a complete list of holiday dates for the relevant jurisdiction. A calendar that ends before the deadline cannot establish the date. Earlier open requests appear in `pending_requests`. A known still-open request at the end of the fifth working day fails. Whether a faster response was required by “promptly” is a separate finding. The copy duty is assessed when request data are supplied.

## Battery passport

The pinned Batteries Regulation is the EU consolidation of 13 August 2026. Article 77 applies from **18 February 2027**, including that day. LMT and EV batteries are in scope regardless of energy capacity. Industrial batteries are in scope only above **2 kWh**, equivalent to **2,000 Wh**. An exactly 2 kWh industrial battery is outside this passport trigger. Supply `capacity` and `capacity_unit` separately. Ampere-hours alone cannot establish energy capacity. Portable and SLI categories are outside Article 77. A larger battery pack, a vehicle or installation does not itself stand in for the category of the individual battery.

Provide a product-bound, dated `battery_classification` finding and the legally qualified category `industrial`, `lmt`, `ev`, `portable` or `sli`. The optional underlier `battery.design` can establish or cross-check the category from its qualified primary purpose (`traction`, `industrial`, `industrial_after_repurposing`, `sli`, `other`), vehicle class (L, M, N, O or other_wheeled), `weight_kg` and `sealed`. A sealed category L traction battery at exactly 25 kg is LMT; above 25 kg it is an EV battery. Traction batteries for categories M, N or O are EV batteries without that weight cutoff. An otherwise unclassified, sealed 5 kg battery with no designated industrial, traction or SLI use is portable. For this single-purpose design profile multiple possible purposes require external qualification. An industrial battery includes certain batteries intended for industrial uses after repurposing. For cells and modules sold directly for end use, qualify the applicable category under Article 1(4). The numeric trigger is applied only once the category is established. `battery.exclusion` is `none` for ordinary goods. Qualified `military_specific` and `space` exclusions implement Article 1(5). `nuclear_safety` concerns equipment specifically designed for the safety of nuclear installations, for which Chapter IX is excluded under Article 1(6).

Article 77 provides for a record for the individual battery. The QR code links its persistent unique identifier. Supply the actual identifier uploaded under Article 77(10), the matching register receipt ID and its date. The existence of a register entry alone cannot establish data accuracy. The packet includes the responsible operator ID and timestamped evidence of correct QR placement, standards compliance, interoperability, role-based free access, authorised storage and updates, integrity, privacy and continuity under Articles 77–78. The QR location is qualified externally, including Article 13(7) exceptions where the nature and size of the battery justify another location. A subcontracted store or authorised agent does not itself become the responsible economic operator.

Use Annex XIII subsection IDs as field keys:

| Fields | Record content and qualified access class |
|---|---|
| 1a–1s | Public information about the model, including marking, rated capacity, chemistry, specific lifecycle parameters and conformity. Use `public`. Field 1k applies to EV batteries. |
| 2a–2d | Detailed composition, spare parts, dismantling and safety. Use `restricted_model` and evidence of the Article 77(2), (6), (9) access policy applicable on the event date. |
| 3 | Test results reserved for notified bodies, market surveillance authorities and the Commission. Use `authorities`. |
| 4a–4d | Individual performance, state of health, lifecycle status and usage history. Use `legitimate_interest`. |

A field may contain a structured value or a reference to a qualified technical record. `annex_xiii_coverage` records the professional finding that values cover the statutory information at the required level and are accurate and current. Field presence and access labels alone are insufficient. For conditionally applicable entries 1c, 1d and 1e, `profile.annex_exclusions` accepts a dated, sourced finding that identifies the entry, battery category and legal basis for exclusion at the event date. The profile does not infer a future implementing act, carbon-performance deadline or exemption from a blank field.

Under Article 77(7), preparation for re-use, preparation for repurposing, repurposing and remanufacturing require a new passport on qualifying market placement or putting into service. A routine sale of an unchanged used battery does not create that new-issue duty. Use `original_passport_ids` from the identified inputs, the new passport's `previous_ids` and evidence of complete predecessor identification. Reusing the predecessor ID, omitting a known predecessor or linking an unrelated one fails. A missing predecessor population, including lawful historical inputs for which no earlier passport can be established, receives individual review. The responsible operator is the one placing the resulting battery on the market or putting it into service. Use `battery.post_preparation_status` for the established status after preparatory operations. Preparation alone does not determine the new state. The individual Annex XIII field 4c must report the actual lifecycle state.

At the waste transition, identify the earlier regulated market action through `original_market_date`, the responsible producer, appointed producer responsibility organisation or selected waste operator, and the qualified responsibility evidence. A waste battery continues to have its passport. After recycling, Article 77(8) ends the passport. Supply the retired record ID and dated evidence of completed recycling and cessation. An explicitly live record at this stage fails the cessation check. This implementation refers pre-application market histories for separate determination before applying the waste or retirement branch.

## Evidence contract and boundaries

Each `facts` entry contains a unique evidence record ID, a Boolean finding, `subject_id`, `valid_from` and `known_from`. Optional `valid_to` and `known_to` are exclusive. Product classification and predecessor completeness bind to `product_id`. Technical, access and quality checks bind to the actual passport ID. A finding for a different product or expired passport cannot establish compliance. The date-qualified `passport` record supplies `available`, `id`, `level`, `subject_id`, `unique_identifier`, `responsible_operator_id`, the carrier, predecessor links and fields. An explicitly unavailable applicable passport fails. Omission expresses unknown availability.

The assessment assumes the supplied legal search and acts are complete for the product and jurisdiction. It does not derive customs classifications, applicable product-group delegated acts, conformity assessments, actual reader authorisations or battery energy from photographs or labels. It evaluates designated product-passport duties. Other obligations, including the remaining battery labelling, chemical, conformity and waste law, require their own assessments.

[ESPR Regulation (EU) 2024/1781, Articles 4, 9–11 and Annex III](https://eur-lex.europa.eu/eli/reg/2024/1781/2024-06-28/eng) · [Batteries Regulation (EU) 2023/1542, Articles 1, 3, 13, 77–78 and Annex XIII](https://eur-lex.europa.eu/eli/reg/2023/1542/2026-08-13/eng)

## Worked transaction

The following example uses a synthetic delegated act and hypothetical evidence for a control unit. It checks an item-specific QR code, a public material field, a restricted repair field, a three-year documentation commitment and a dated backup. Pass the object as named arguments. Its expected result is PASS.

```json
{
  "as_of": "2027-02-18",
  "known_at": "2027-02-18",
  "transaction": {
    "jurisdiction": "EU",
    "event": "place_on_market",
    "product_id": "control-product",
    "product_group": "control-units",
    "item_id": "serial-55",
    "operator_id": "maker-61",
    "original_passport_ids": [],
    "customer_personal_data": false,
    "expected_life_days": 1095,
    "facts": {
      "data_quality": {
        "id": "e-data_quality",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "carrier_standard": {
        "id": "e-carrier_standard",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "interoperability": {
        "id": "e-interoperability",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "free_role_access": {
        "id": "e-free_role_access",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "authorised_storage_and_writes": {
        "id": "e-authorised_storage_and_writes",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "integrity_security": {
        "id": "e-integrity_security",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "continuity": {
        "id": "e-continuity",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "precontract_access": {
        "id": "e-precontract_access",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      },
      "backup_copy": {
        "id": "e-backup_copy",
        "subject_id": "record-55",
        "value": true,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      }
    },
    "passport": {
      "id": "record-55",
      "available": true,
      "level": "item",
      "subject_id": "serial-55",
      "unique_identifier": "item-uid-55",
      "responsible_operator_id": "maker-61",
      "carrier": {
        "kind": "QR",
        "position": "product",
        "linked_identifier": "item-uid-55"
      },
      "fields": {
        "material": {
          "value": "polymer housing",
          "access": "public"
        },
        "repair": {
          "value": "instruction-R4",
          "access": "repairer"
        }
      },
      "previous_ids": [],
      "available_through": "2031-02-20",
      "valid_from": "2027-01-01",
      "known_from": "2027-01-01"
    }
  },
  "profile": {
    "id": "framework-review",
    "version": "1",
    "source": "illustrative dated legal file",
    "kind": "espr_passport",
    "scope": {
      "jurisdiction": "EU"
    },
    "scope_review": {
      "id": "scope-55",
      "source": "Synthetic scope assessment",
      "product_group": "control-units",
      "conclusion": "act_identified",
      "act_ids": [
        "example-act"
      ],
      "valid_from": "2027-01-01",
      "known_from": "2027-01-01"
    },
    "acts": [
      {
        "id": "example-act",
        "version": "1",
        "source": "Synthetic act in a worked example",
        "basis": "ESPR_ARTICLE_4",
        "product_groups": [
          "control-units"
        ],
        "applies_from": "2027-02-01",
        "effect": "requires_passport",
        "level": "item",
        "carriers": [
          "QR"
        ],
        "positions": [
          "product"
        ],
        "required_fields": {
          "material": "public",
          "repair": "repairer"
        },
        "retention_days": 1095,
        "valid_from": "2027-01-01",
        "known_from": "2027-01-01"
      }
    ],
    "valid_from": "2027-01-01",
    "known_from": "2027-01-01"
  }
}
```

## Worked second-life battery

This synthetic operator puts a repurposed 2.4 kWh industrial module into service on the first application date. Two identified original passports are linked to its new item passport. The field values refer to qualified source records in the example file. The expected status is PASS. Omitting either prior ID produces BLOCK.

```json
{
  "transaction": {
    "jurisdiction": "EU",
    "event": "put_into_service",
    "product_id": "storage-module-1",
    "product_group": "battery",
    "item_id": "module-027",
    "operator_id": "second-life-operator",
    "original_passport_ids": [
      "original-1",
      "original-2"
    ],
    "battery": {
      "category": "industrial",
      "capacity": "2.4",
      "capacity_unit": "kWh",
      "lifecycle": "repurposing",
      "exclusion": "none"
    },
    "facts": {
      "data_quality": {
        "id": "verified-data_quality",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "carrier_standard": {
        "id": "verified-carrier_standard",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "interoperability": {
        "id": "verified-interoperability",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "free_role_access": {
        "id": "verified-free_role_access",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "authorised_storage_and_writes": {
        "id": "verified-authorised_storage_and_writes",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "integrity_security": {
        "id": "verified-integrity_security",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "continuity": {
        "id": "verified-continuity",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "qr_placement": {
        "id": "verified-qr_placement",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "annex_xiii_coverage": {
        "id": "verified-annex_xiii_coverage",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "article77_access": {
        "id": "verified-article77_access",
        "subject_id": "battery-record-27",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "battery_classification": {
        "id": "e-battery_classification",
        "subject_id": "storage-module-1",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      },
      "originals_complete": {
        "id": "e-originals_complete",
        "subject_id": "storage-module-1",
        "value": true,
        "valid_from": "2027-02-01",
        "known_from": "2027-02-01"
      }
    },
    "passport": {
      "id": "battery-record-27",
      "available": true,
      "level": "item",
      "subject_id": "module-027",
      "unique_identifier": "unit-uid-27",
      "responsible_operator_id": "second-life-operator",
      "carrier": {
        "kind": "QR",
        "position": "battery",
        "linked_identifier": "unit-uid-27"
      },
      "previous_ids": [
        "original-1",
        "original-2"
      ],
      "registry": {
        "identifier": "unit-uid-27",
        "receipt_id": "registry-27",
        "uploaded_on": "2027-02-18"
      },
      "fields": {
        "1a": {
          "value": "qualified-record-1a",
          "access": "public"
        },
        "1b": {
          "value": "qualified-record-1b",
          "access": "public"
        },
        "1c": {
          "value": "qualified-record-1c",
          "access": "public"
        },
        "1d": {
          "value": "qualified-record-1d",
          "access": "public"
        },
        "1e": {
          "value": "qualified-record-1e",
          "access": "public"
        },
        "1f": {
          "value": "qualified-record-1f",
          "access": "public"
        },
        "1g": {
          "value": {
            "amount": "48",
            "unit": "Ah"
          },
          "access": "public"
        },
        "1h": {
          "value": {
            "min": 47,
            "nominal": 50,
            "max": 54,
            "unit": "V"
          },
          "access": "public"
        },
        "1i": {
          "value": "qualified-record-1i",
          "access": "public"
        },
        "1j": {
          "value": "qualified-record-1j",
          "access": "public"
        },
        "1l": {
          "value": "qualified-record-1l",
          "access": "public"
        },
        "1m": {
          "value": "qualified-record-1m",
          "access": "public"
        },
        "1n": {
          "value": "qualified-record-1n",
          "access": "public"
        },
        "1o": {
          "value": "qualified-record-1o",
          "access": "public"
        },
        "1p": {
          "value": "qualified-record-1p",
          "access": "public"
        },
        "1q": {
          "value": "qualified-record-1q",
          "access": "public"
        },
        "1r": {
          "value": "qualified-record-1r",
          "access": "public"
        },
        "1s": {
          "value": "qualified-record-1s",
          "access": "public"
        },
        "2a": {
          "value": "qualified-record-2a",
          "access": "restricted_model"
        },
        "2b": {
          "value": "qualified-record-2b",
          "access": "restricted_model"
        },
        "2c": {
          "value": "qualified-record-2c",
          "access": "restricted_model"
        },
        "2d": {
          "value": "qualified-record-2d",
          "access": "restricted_model"
        },
        "3": {
          "value": "qualified-record-3",
          "access": "authorities"
        },
        "4a": {
          "value": "qualified-record-4a",
          "access": "legitimate_interest"
        },
        "4b": {
          "value": "qualified-record-4b",
          "access": "legitimate_interest"
        },
        "4c": {
          "value": "repurposed",
          "access": "legitimate_interest"
        },
        "4d": {
          "value": "qualified-record-4d",
          "access": "legitimate_interest"
        }
      },
      "valid_from": "2027-02-01",
      "known_from": "2027-02-01"
    }
  },
  "profile": {
    "id": "battery-article77",
    "kind": "battery_passport",
    "version": "2026-08-13",
    "scope": {
      "jurisdiction": "EU"
    },
    "source": "https://eur-lex.europa.eu/eli/reg/2023/1542/2026-08-13/eng",
    "valid_from": "2026-08-13",
    "known_from": "2026-08-13"
  },
  "as_of": "2027-02-18",
  "known_at": "2027-02-18"
}
```
