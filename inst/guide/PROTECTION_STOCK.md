# Choosing stock when supply delay and demand coincide

Use `inventory.safety_stock` in Python or `inventory_safety_stock` in R to size the stock available at the start of one protection period. Each path supplies its probability, replenishment lead time and daily demand. Day one is the first day exposed. Demand on the final day of lead time plus review time is included. Additional days in the path fall outside the calculation. Probabilities must sum to one. The caller supplies the path distribution at the time of the decision.

For each path, sum demand over its own lead time plus the common review period to obtain X. The cycle service level of a candidate stock S is the probability that X is at most S. The unit-based measure in this profile is the expected quantity served immediately divided by expected demand, E[min(X,S)] / E[X]. The calculation assumes stock available at the start and a single protected period without interim replenishment. A zero denominator produces an undefined unit measure. The output also reports E[max(X-S,0)], the expected shortage in physical units. A steady-state replenishment policy requires its own cycle and inventory-position model.

| Scenario | Probability | Lead days | Daily demand | Protection demand with one review day |
| --- | ---: | ---: | ---: | ---: |
| Ordinary | 0.5 | 1 | 1 | 2 |
| Disruption | 0.5 | 3 | 4 | 16 |

With a cycle service target of 50%, two units suffice. For an 80% target on units served and feasible levels of 2, 8, 12, 13 and 16, select 13. This covers half of cycles fully and 15 of every 18 demanded units in expectation. Stock of 12 covers only 14 of 18 units. If high demand instead coincides with the short lead time, protection demand becomes 8 or 4 and its mean falls from 9 to 6.

The independent random-sum profile and the finite aggregate demand profile remain available for inputs already expressed as moments or protection-period quantities. The distinction between cycle service and unit service is discussed in the [MIT Logistics Systems inventory lecture](https://ocw.mit.edu/courses/esd-260j-logistics-systems-fall-2006/resources/lect11/).
