"""Read structured EUCTR results from the ctrdata SQLite snapshot."""

import json
import re
import sqlite3
import sys
from pathlib import Path


def objects(value):
    if isinstance(value, dict):
        return [value]
    return value if isinstance(value, list) else []


def index(container, key):
    return {row["id"]: row for row in objects(container.get(key))}


def value(node):
    return (node or {}).get("value")


def labels(rows, key):
    return [row.get(key) for row in rows]


def text_list(items):
    return json.dumps(items, ensure_ascii=False) if items else None


def protocol_text(value):
    if not isinstance(value, str):
        return None
    value = value.strip()
    return None if value in ("", "Information not present in EudraCT") else value


def extract_products(trial):
    # D.3.11 flags describe the medicinal product, including device combinations.
    products = []
    for product in objects(trial.get("dimp")):
        flags = {
            key.split("_", 1)[0]: protocol_text(value)
            for key, value in product.items() if key.startswith("d311")
        }
        positive = {key for key, value in flags.items() if value == "Yes"}
        role = protocol_text(product.get("d12_and_d13_imp_role"))
        chemical = "d3111" in positive
        biological = bool(positive & {
            "d3112", "d31131", "d31133", "d3116", "d3117", "d3119",
        })
        category = None
        if role == "Test":
            if positive & {"d31134", "d3114"}:
                category = "combination_product"
            elif "d31132" in positive:
                category = "genetic"
            elif chemical != biological:
                category = "drug" if chemical else "biological"
        products.append(dict(
            product_id=product.get("_dimp"), role=role,
            product_name=protocol_text(product.get("d31_product_name")),
            product_code=protocol_text(product.get("d32_product_code")),
            trade_name=protocol_text(product.get("d2111_trade_name")),
            reported_flags=json.dumps(flags, ensure_ascii=False),
            intervention_type=category,
        ))
    return products


def extract_trial(record_id, trial):
    trial_id = re.match(r"^\d{4}-\d{6}-\d{2}", record_id).group()
    for key in ("eudractNumber", "a2_eudract_number"):
        if trial.get(key) and trial[key] != trial_id:
            raise ValueError(f"{record_id}: unexpected {key} {trial[key]!r}")

    sets = index(trial.get("subjectAnalysisSets") or {}, "subjectAnalysisSet")
    disposition = trial.get("subjectDisposition") or {}
    periods = objects((disposition.get("postAssignmentPeriods") or {})
                      .get("postAssignmentPeriod"))
    arms = {}
    disjoint_arm_sets = []
    for period in periods:
        period_arms = index(period.get("arms") or {}, "arm")
        arms.update(period_arms)
        if period.get("mutuallyExclusiveArms") == "true":
            disjoint_arm_sets.append(period_arms.keys())
    baseline = [p for p in periods if p.get("baselinePeriod") == "true"]
    allocation = [value(p.get("allocation")) for p in baseline or periods[:1]]
    info = trial.get("trialInformation") or {}
    countries = objects((info.get("countrySubjectCounts") or {}).get("countrySubjectCount"))
    country_ids = [(row.get("country") or {}).get("eutctId") for row in countries]
    country_counts = labels(countries, "subjects")
    enrollment = None
    if (country_ids and all(country_ids) and len(set(country_ids)) == len(country_ids)
            and all(re.fullmatch(r"[0-9]+", str(n)) for n in country_counts)):
        enrollment = sum(map(int, country_counts)) or None
    endpoints = objects((trial.get("endPoints") or {}).get("endPoint"))
    products = extract_products(trial)
    # This is the ClinicalTrials.gov priority restricted to EUCTR mapped types.
    priority = ("drug", "biological", "genetic", "combination_product")
    reported_types = {product["intervention_type"] for product in products}
    intervention_types = [item for item in priority if item in reported_types]
    sponsors = objects(trial.get("b1_sponsor"))
    sponsor_names = [protocol_text(s.get("b11_name_of_sponsor")) for s in sponsors]
    sponsor_status = [
        protocol_text(s.get("b31_and_b32_status_of_the_sponsor")) for s in sponsors
    ]
    metadata = dict(
        id=record_id, trial_id=trial_id, enrollment=enrollment,
        randomisation_raw=trial.get("e811_randomised"),
        allocation_raw=text_list([x for x in allocation if x]),
        date=trial.get(
            "x6_date_on_which_this_record_was_first_entered_in_the_eudract_database"
        ),
        completion_date=info.get("globalEndOfTrialDate"),
        efficacy=trial.get("e65_efficacy"),
        official_title=protocol_text(trial.get("a3_full_title_of_the_trial")),
        sponsor_names=text_list(list(dict.fromkeys(filter(None, sponsor_names)))),
        sponsor_status=text_list(list(dict.fromkeys(filter(None, sponsor_status)))),
        therapeutic_area=protocol_text(trial.get("e112_therapeutic_area")),
        medical_condition=protocol_text(
            trial.get("e11_medical_conditions_being_investigated")
        ),
        meddra_classification=text_list([
            row for row in objects(trial.get("e12_meddra_classification"))
            if protocol_text(row.get("e12_term"))
        ]),
        controlled=protocol_text(trial.get("e81_controlled")),
        open_label=protocol_text(trial.get("e812_open")),
        single_blind=protocol_text(trial.get("e813_single_blind")),
        double_blind=protocol_text(trial.get("e814_double_blind")),
        parallel_group=protocol_text(trial.get("e815_parallel_group")),
        cross_over=protocol_text(trial.get("e816_cross_over")),
        comparator_medicinal_product=protocol_text(
            trial.get("e821_other_medicinal_products")
        ),
        comparator_placebo=protocol_text(trial.get("e822_placebo")),
        comparator_other=protocol_text(trial.get("e823_other")),
        intervention_types_all=";".join(sorted(intervention_types)) or None,
        intervention_type_n=len(intervention_types),
        intervention_type_primary=intervention_types[0] if intervention_types else None,
        phase_code="".join(str(i) for i, key in enumerate((
            "e71_human_pharmacology_phase_i",
            "e72_therapeutic_exploratory_phase_ii",
            "e73_therapeutic_confirmatory_phase_iii",
            "e74_therapeutic_use_phase_iv",
        ), 1) if trial.get(key) == "Yes"),
    )

    primary, effects = [], []
    for endpoint_order, endpoint in enumerate(endpoints, 1):
        if value(endpoint.get("type")) != "ENDPOINT_TYPE.primary":
            continue
        endpoint_fields = dict(
            endpoint_order=endpoint_order, endpoint_id=endpoint.get("id"),
            endpoint_title=endpoint.get("title"),
            endpoint_time_frame=endpoint.get("timeFrame"),
            endpoint_description=endpoint.get("description"),
        )
        analyses = objects(
            (endpoint.get("statisticalAnalyses") or {}).get("statisticalAnalysis")
        )
        primary.append(dict(endpoint_fields, n_reported_analyses=len(analyses)))

        arm_groups = index(endpoint.get("armReportingGroups") or {},
                           "armReportingGroup")
        set_groups = index(endpoint.get("subjectAnalysisSetReportingGroups") or {},
                           "subjectAnalysisSetReportingGroup")
        for analysis_order, analysis in enumerate(analyses, 1):
            linked = []
            linked_sets = []
            for key, groups, definitions, ref in (
                ("armComparisonGroupId", arm_groups, arms, "armId"),
                ("subjectAnalysisSetComparisonGroupId", set_groups, sets,
                 "subjectAnalysisSetId"),
            ):
                refs = analysis.get(key) or []
                for group_id in [refs] if isinstance(refs, str) else refs:
                    group = groups.get(group_id, {})
                    definition = definitions.get(group.get(ref, group_id), {})
                    link = dict(
                        group_id=group_id, definition_id=definition.get("id"),
                        title=definition.get("title"),
                        description=definition.get("description"),
                        type=value(definition.get("type")),
                        subjects=group.get("subjects"),
                    )
                    linked.append(link)
                    if key == "subjectAnalysisSetComparisonGroupId":
                        linked_sets.append(link)

            sizes = labels(linked, "subjects")
            groups = labels(linked, "group_id")
            # Counts can be added only within a period with exclusive arms.
            arm_ids = {row["definition_id"] for row in linked}
            disjoint_arms = (not linked_sets and len(arm_ids) == len(groups)
                             and any(arm_ids <= ids for ids in disjoint_arm_sets))
            n = None
            if (sizes and all(re.fullmatch(r"[1-9]\d*", str(s)) for s in sizes)
                    and (len(sizes) == 1 or disjoint_arms)):
                n = sum(map(int, sizes))

            # Use explicit roles for a pair, regardless of registry group order.
            n_t = n_c = None
            if n is not None and len(linked) == 2:
                kinds = labels(linked, "type")
                if kinds.count("ARM_TYPE.experimental") == 1:
                    t = kinds.index("ARM_TYPE.experimental")
                    c = 1 - t
                    if kinds[c] in {"ARM_TYPE.activeComp", "ARM_TYPE.placeboComp",
                                    "ARM_TYPE.noImp"}:
                        n_t, n_c = int(sizes[t]), int(sizes[c])

            test = analysis.get("statisticalHypothesisTest") or {}
            parameter = analysis.get("parameterEstimate") or {}
            ci = parameter.get("confidenceInterval") or {}
            effects.append(dict(
                endpoint_fields, analysis_order=analysis_order,
                analysis_id=analysis.get("id"), analysis_title=analysis.get("title"),
                analysis_description=analysis.get("description"),
                analysis_comment=analysis.get("comment"),
                analysis_type=value(analysis.get("type")),
                analysis_specification=value(analysis.get("analysisSpecification")),
                test_method=value(test.get("method")),
                test_method_other=test.get("otherMethod"),
                pval=test.get("value"), trunc=test.get("valueEqualityRelation"),
                estimate=parameter.get("pointEstimate"),
                estimand=value(parameter.get("type")),
                estimand_other=parameter.get("otherType"),
                lower=ci.get("lowerLimit"), upper=ci.get("upperLimit"),
                side=value(ci.get("sides")), level=ci.get("percentage"),
                groups=text_list(linked), n=n, n_t=n_t, n_c=n_c,
                linked_subgroup=any(t == "SBJ_ANALYSIS_SET_TYPE.subgroup"
                                    for t in labels(linked_sets, "type")),
                linked_population_text=" ".join(
                    str(x) for key in ("title", "description")
                    for x in labels(linked_sets, key) if x
                ),
            ))
    return dict(metadata, products=products, endpoints=primary, analyses=effects)


if __name__ == "__main__":
    with sqlite3.connect(Path(sys.argv[1]).resolve().as_uri() + "?mode=ro",
                         uri=True) as db, open(sys.argv[2], "w", encoding="utf-8") as out:
        for record_id, trial in db.execute("SELECT _id, json(json) FROM euctr"):
            if record_id == "meta-info":
                continue
            extracted = extract_trial(record_id, json.loads(trial))
            out.write(json.dumps(extracted, ensure_ascii=False) + "\n")
