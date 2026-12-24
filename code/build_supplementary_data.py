"""Combine the result tables written by code/R into one workbook, Supplementary Data 1.

Usage: python code/build_supplementary_data.py tables supplementary/Supplementary_Data_1.xlsx
"""
import csv
import os
import sys

from openpyxl import Workbook
from openpyxl.styles import Alignment, Font
from openpyxl.utils import get_column_letter

TABLES = [
    ("gaps_within_household", "Member-level gaps within households and between households in the same EA, by country and round (Tables S4, S5, S6, S19; Fig. 2)", "08_gaps.R"),
    ("gaps_household_level", "Female- vs male-headed households, anyone reported, EA FE (Table S19)", "08_gaps.R"),
    ("variance_split", "Variance in being reported between EAs, between households and within households (Table S10, Fig. S1)", "08_gaps.R"),
    ("respondent_switch", "Respondent effects across and within households, consecutive-round changes, placebo, pooled, symmetric and balance estimates (Tables 2, S14, S21)", "09_respondent.R"),
    ("respondent_switch_event", "Wife-minus-husband means before and after, by respondent transition (Fig. 4)", "09_respondent.R"),
    ("enumerator_fe_malawi", "Malawi respondent effects with enumerator fixed effects (Table S14)", "09_respondent.R"),
    ("recipient_cap_audit", "Recipient lists: slots, entries at the cap, repeated IDs, IDs per entry (Tables 1, S1)", "10_lists.R"),
    ("malawi_codings", "Malawi gaps under the released, cleaned and first-listed codings (Table S2)", "10_lists.R"),
    ("nigeria_first_listed", "Nigeria gaps with the released coding and the first-listed member (Table S3)", "10_lists.R"),
    ("first_listed_by_respondent", "Member listed first in each entry, by who answered (Table S15)", "10_lists.R"),
    ("channel_gaps", "Female gap by advice channel, rounds pooled (Table S8, Fig. 6)", "11_channels.R"),
    ("nigeria_north_south", "Nigeria north-south interactions and marriage-type gaps (Table S13, Fig. 5b)", "11_channels.R"),
    ("nigeria_zone_gaps", "Nigeria female gap within households by zone and round (Fig. 5a)", "11_channels.R"),
    ("ethiopia_holders", "Ethiopia holders: extension programme and advisory services by sex and poverty (Table S9, Fig. 7)", "12_ethiopia.R"),
    ("asset_vs_consumption", "Asset index against consumption poverty in Nigeria and Uganda (Table S18)", "13_poverty_assets.R"),
    ("rainfall_interactions", "Rainfall interactions with the female and poverty gaps (Table S11, Fig. S2)", "14_rainfall.R"),
    ("rainfall_series", "Rainfall anomaly and share of households in a dry season, by survey round (Fig. S2)", "14_rainfall.R"),
    ("advice_practice", "Nigeria advice and practice use, same-round, panel and robustness estimates (Table S12, Fig. S3)", "15_advice_practice.R"),
    ("test_families_qvalues", "Test families with p-values, sharpened q-values and minimum detectable effects (Tables S6, S7)", "16_inference.R"),
    ("clogit_wife_vs_head", "Conditional logit, wife vs husband, household strata (Table S16)", "16_inference.R"),
    ("balanced_panels", "Wife gap on balanced panels (Table S17)", "16_inference.R"),
    ("ghana_respondent_household_contact", "Ghana 2017/18 household extension contact when a woman answered (Table S20)", "06_ghana.R"),
    ("ghana_sensitivity", "Ghana 2017/18 sensitivity of the respondent effect to unobserved selection (Table S20 note)", "06_ghana.R"),
]


def number(x):
    try:
        v = float(x)
    except ValueError:
        return x
    return int(v) if v.is_integer() and "." not in x and "e" not in x.lower() else v


def main(src, out):
    wb = Workbook()
    wb.properties.creator = "Benjamin Narh-Madey"
    toc = wb.active
    toc.title = "Contents"
    toc.append(["Supplementary Data 1. Result tables for: Proxy reporting shapes gender gaps in farm advice in sub-Saharan Africa"])
    toc["A1"].font = Font(bold=True)
    toc.append([])
    toc.append(["Sheet", "Contents", "Script", "Rows"])
    for c in toc[3]:
        c.font = Font(bold=True)
    for i, (name, desc, script) in enumerate(TABLES, start=1):
        path = os.path.join(src, name + ".csv")
        with open(path, newline="", encoding="utf-8") as f:
            rows = list(csv.reader(f))
        sheet = f"T{i:02d}"
        ws = wb.create_sheet(sheet)
        ws.append([desc])
        ws["A1"].font = Font(bold=True)
        ws.append([])
        ws.append(rows[0])
        for c in ws[3]:
            c.font = Font(bold=True)
        for r in rows[1:]:
            ws.append([number(x) if x not in ("NA", "") else None for x in r])
        for j in range(1, len(rows[0]) + 1):
            ws.column_dimensions[get_column_letter(j)].width = 16
        ws.freeze_panes = "A4"
        toc.append([sheet, desc, script, len(rows) - 1])
    toc.column_dimensions["A"].width = 8
    toc.column_dimensions["B"].width = 110
    toc.column_dimensions["C"].width = 22
    for row in toc.iter_rows(min_row=4):
        row[1].alignment = Alignment(wrap_text=True)
    toc.append([])
    toc.append(["Estimates are proportions (multiply by 100 for percentage points) unless a column says otherwise. se: standard error clustered by enumeration area. "
                "n: observations; G: clusters; nfe: fixed-effect groups. Survey data are not included; see the README for sources."])
    os.makedirs(os.path.dirname(out), exist_ok=True)
    wb.save(out)


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
