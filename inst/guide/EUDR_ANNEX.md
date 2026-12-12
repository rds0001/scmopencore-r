# EUDR product coverage from a dated CN classification

A supplier sells new wooden flat pallets as merchandise. Another supplier presents the same model of pallet carrying its goods. Both declarations use CN 4415 20 20. The item's use and condition determine how the packing exclusions in the **ex 4415** entry apply. The included Python and R examples named `eudr_annex` evaluate both sales. The first returns `OK / ANNEX_INCLUDED` on evidence of an ordinary sale of new pallets. The second returns `NOT_APPLICABLE / ANNEX_EXCLUSION` when the evidence establishes all the conditions for the reusable-packing exclusion.

## Call and interpretation

Use `trade.eudr(transaction, as_of, known_at)` or `trade_eudr(transaction, as_of, known_at)`. For an Annex I enquiry, set `transaction.assessment="annex_i"` and supply a `product`. For an actual transaction, add the same product to the existing role-specific inputs. The returned transaction includes `value.annex`. An included Annex I item proceeds to its Article 38 application date and the separate role, production and due-diligence tests. A conflicting declared commodity or scope flag requires resolution. Existing qualified scope inputs can still be used without the product profile. The profile covers one classified item and one commodity relationship per assessment. Split mixed uses and partly exempt quantities into documented homogeneous portions.

Supply a customs classification already established for this product and date. The code accepts eight digits as a string, either contiguous or grouped 4+2+2, and preserves leading zeros. Supply the reference to the declaration, binding tariff information or qualified classification file as `classification_id`. The library tests membership in the statutory lists; customs code assignment, CN-year validity and the accuracy of the supporting file remain with the classifier. A missing or retired classification returns `UNDETERMINED`.

`as_of` selects the statutory table and validity of the evidence. `known_at` is the available-information cutoff. Every classification and product finding has ISO `valid_from` and `known_from` dates. Optional `valid_to` and `known_to` dates are exclusive. The integrated role calculation also observes the stated review day, if earlier. Scope evidence is dated by civil day. If crucial changes occur within a day, settle their order using contemporaneous supporting records before declaring the fact.

| Result | Meaning |
| --- | --- |
| `OK / ANNEX_INCLUDED` | This classified lot meets the applicable Annex I description and conditions. |
| `NOT_APPLICABLE / OUTSIDE_ANNEX` | The classified CN8 fits no listed prefix in that edition. |
| `NOT_APPLICABLE / ANNEX_EXCLUSION` | A qualifying finding establishes an exclusion or the goods fall outside the specified commodity or description. |
| `NOT_APPLICABLE / BEFORE_ANNEX_APPLICATION` | The amended table lists the entry, but its special application day is still ahead. |
| `UNDETERMINED / ANNEX_FACTS_MISSING` | Listed features require a valid finding. The result names the missing facts. |
| `UNDETERMINED / RULE_VERSION_UNAVAILABLE` | The requested edition predates the supported period or its official publication was not known by the cutoff. |

Results record the normalized CN8, matched prefix, commodity, ex-marker, special start if any, legal edition, CELEX identifiers and considered evidence IDs. An established exclusion suffices even where other facts remain unresolved.

## Legal editions

| Scope day | Table used |
| --- | --- |
| From 29 June 2023 through 25 December 2025 | Original Annex I. The 2024 postponement changed application dates without changing the product table. |
| 26 December 2025 through 17 September 2026 | The original table with the ex-Chapter 49 printed-products entry removed. |
| From 18 September 2026 | Consolidated Annex I incorporating Delegated Regulation (EU) 2026/2102. Its 18 postponed entries first apply on 30 December 2027, inclusive. Examples include frozen cattle tongues, coffee extracts, certain palm derivatives and specified soaps. |

Thus an assessment of paper printed books in December 2025 can find the applicable listing until the 25th. Soya seed under CN 1201 10 00 was within heading 1201 in the earlier lists. The September 2026 table instead lists 1201 90 00. This historical enquiry determines the listing on the selected day. It does not reconstruct historical obligations from earlier versions of Article 38. The integrated role assessment uses the 18 September 2026 consolidation. Dates after it project that edition, including its legislated deferred entries. The original, December 2025 and September 2026 product tables require knowledge of official publication on 9 June 2023, 23 December 2025 and 17 September 2026 respectively. [Original Regulation (EU) 2023/1115, Annex I](https://eur-lex.europa.eu/eli/reg/2023/1115/oj/eng) · [Regulation (EU) 2024/3234](https://eur-lex.europa.eu/eli/reg/2024/3234/oj/eng) · [Regulation (EU) 2025/2650, Article 1(26) and Article 2](https://eur-lex.europa.eu/eli/reg/2025/2650/oj/eng) · [Delegated Regulation (EU) 2026/2102, Articles 1–2 and Annex](https://eur-lex.europa.eu/eli/reg_del/2026/2102/oj/eng).

## Evidence fields

Each member of `product.facts` has `id`, a Boolean `value`, and the two start dates. Record false explicitly when the evidence rules out an applicable exclusion. Omission or an unknown value leaves the question open. A field named `*_exclusion` is true only if its full legal conditions hold for this assessment unit.

| Field | Finding the source must establish |
| --- | --- |
| `relevant_commodity` | The product contains, was fed with or was made using the relevant commodity as applicable. In the September 2026 text, the cattle note concerns Bos and the stated subgenera, the palm note concerns Elaeis spp., and the rubber note concerns Hevea brasiliensis. Pure bamboo, rattan and other woody materials outside the wood note do not qualify. Live bovines outside subheadings 0102 21 and 0102 29 are excluded directly. |
| `description_matches` | For an ex entry, the product satisfies the exact statutory product description within the named CN prefix. For instance, purity, feedstock, preparation and manufacturing route can matter for chemicals. |
| `lifecycle_waste_exclusion` | Entirely made from material that completed its lifecycle and would otherwise have been discarded as waste. Apply the introductory proviso concerning by-products of processes involving material that was not waste. A recycled percentage alone is insufficient. |
| `sample_exclusion` | From September 2026, the sample has negligible value and quantity. Its presentation and volume permit use only to solicit orders of the represented goods. |
| `test_exclusion` | From September 2026, the specified examination, analysis or test determines composition, quality or other technical characteristics for the permitted purposes. The material is entirely consumed or destroyed, or kept or returned solely under relevant legal or contractual testing obligations. |
| `waste_exclusion`, `recovered_exclusion` | A row-specific statutory waste or recovered-material exclusion. Chapter 47/48 terms include products derived from recovered products. |
| `used_exclusion` | The specific row excludes the actual used or second-hand product. |
| `single_use_packing_exclusion` | Single-use packing exclusively carries, supports or protects other goods and is presented with those goods under the stated market/export conditions. |
| `reusable_packing_exclusion` | Repetitive-use suitability, presentation with another product and exclusive carrying/protective use are established, from first use for that purpose onward. |
| `correspondence_marketing_exclusion` | Chapter 48 correspondence, or qualified information/marketing materials accompanying another product exclusively or supplied free for those purposes. |
| `medicinal_exclusion` | The assessed quantity is used to manufacture qualifying human or veterinary medicinal products under the acts specified in that palm-derivative entry. |
| `packing_exclusion`, `bamboo_recovered_exclusion` | In the original and December 2025 editions, apply the old heading 4415 packing exclusion and the old Chapters 47/48 bamboo/recovered restriction, respectively. |

The profile requests row-specific exclusions only where the selected edition attaches them. A completed positive finding is a scope result. For an actual operator or trader, complete the corresponding obligation profile and evidence of origin and chain activity. [Consolidated Regulation (EU) 2023/1115, Articles 1–5, 37–38 and Annex I, pages 41–51](https://eur-lex.europa.eu/eli/reg/2023/1115/2026-09-18/eng).
