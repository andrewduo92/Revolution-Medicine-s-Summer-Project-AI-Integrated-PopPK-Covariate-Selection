from pathlib import Path
import shutil
import re
import pandas as pd

from openpyxl import Workbook
from openpyxl.styles import (
    Font, PatternFill, Border, Side, Alignment
)
from openpyxl.utils import get_column_letter
from openpyxl.drawing.image import Image as XLImage


# ============================================================
# CONFIGURATION
# ============================================================

ROOT = Path.home() / "AI-integrated-PopPK-model"

APPENDIX_ROOT = (
    ROOT /
    "Final Report - Classic popPK validation workflow" /
    "appendix_packages"
)

packages = sorted([
    p for p in APPENDIX_ROOT.iterdir()
    if p.is_dir()
    and p.name.startswith("AICD3_Six_Scenario_Appendix_")
])

if not packages:
    raise FileNotFoundError(
        "No AICD3_Six_Scenario_Appendix_* folder was found."
    )

PACKAGE = packages[-1]

CLASSICAL_ROOT = PACKAGE / "01_Classical_PopPK"
FIGURE_ROOT = PACKAGE / "03_PPT_Figures" / "Classical"

OUTPUT = PACKAGE / "AICD3_Classical_PopPK_Appendix_Master.xlsx"

EASY_OUTPUT = ROOT / "AICD3_Classical_PopPK_Appendix_Master.xlsx"


SCENARIOS = [
    ("Reference", "Ref"),
    ("High_IIV", "HighIIV"),
    ("Linear_Dependence", "LinDep"),
    ("Low_Frequency", "LowFreq"),
    ("Nonlinear_XOR", "XOR"),
    ("Reduced_N50", "N50"),
]


# ============================================================
# STYLING
# ============================================================

NAVY = "17365D"
BLUE = "1F4E78"
LIGHT_BLUE = "D9EAF7"
LIGHTER_BLUE = "EAF3F8"
GRAY = "E7E6E6"
LIGHT_GRAY = "F2F2F2"
GREEN = "E2F0D9"
ORANGE = "FCE4D6"
WHITE = "FFFFFF"
BLACK = "000000"

thin_gray = Side(
    style="thin",
    color="D9D9D9"
)


def style_title(cell):
    cell.font = Font(
        bold=True,
        size=16,
        color=WHITE
    )
    cell.fill = PatternFill(
        "solid",
        fgColor=NAVY
    )
    cell.alignment = Alignment(
        horizontal="left",
        vertical="center"
    )


def style_section(cell):
    cell.font = Font(
        bold=True,
        size=12,
        color=WHITE
    )
    cell.fill = PatternFill(
        "solid",
        fgColor=BLUE
    )
    cell.alignment = Alignment(
        horizontal="left",
        vertical="center"
    )


def style_header(cell):
    cell.font = Font(
        bold=True,
        color=WHITE
    )
    cell.fill = PatternFill(
        "solid",
        fgColor=BLUE
    )
    cell.alignment = Alignment(
        horizontal="center",
        vertical="center",
        wrap_text=True
    )


def clean_value(v):
    if pd.isna(v):
        return None

    if hasattr(v, "item"):
        try:
            return v.item()
        except Exception:
            pass

    return v


def safe_read_csv(path):
    try:
        return pd.read_csv(path)
    except Exception as e:
        print(f"WARNING: unable to read {path}")
        print(f"         {e}")
        return pd.DataFrame()


def autofit(ws, max_width=40):
    widths = {}

    for row in ws.iter_rows():
        for cell in row:

            if cell.value is None:
                continue

            text = str(cell.value)
            length = min(
                len(text) + 2,
                max_width
            )

            col = cell.column

            widths[col] = max(
                widths.get(col, 0),
                length
            )

    for col_idx, width in widths.items():
        ws.column_dimensions[
            get_column_letter(col_idx)
        ].width = max(10, width)


def write_dataframe(
    ws,
    df,
    start_row,
    table_title=None,
    source=None
):
    """
    Write a dataframe as a formatted table.
    Returns next available row.
    """

    row = start_row

    if table_title:
        ws.merge_cells(
            start_row=row,
            start_column=1,
            end_row=row,
            end_column=max(2, len(df.columns))
        )

        c = ws.cell(row=row, column=1)
        c.value = table_title
        style_section(c)

        ws.row_dimensions[row].height = 22
        row += 1

    if source:
        c = ws.cell(
            row=row,
            column=1,
            value=f"Source: {source}"
        )

        c.font = Font(
            italic=True,
            size=9,
            color="666666"
        )

        row += 1

    if df.empty:

        c = ws.cell(
            row=row,
            column=1,
            value="No rows available."
        )

        c.font = Font(
            italic=True,
            color="777777"
        )

        return row + 2

    # Header
    for col_idx, col_name in enumerate(
        df.columns,
        start=1
    ):
        c = ws.cell(
            row=row,
            column=col_idx,
            value=str(col_name)
        )
        style_header(c)

    row += 1

    # Data
    for _, record in df.iterrows():

        for col_idx, value in enumerate(
            record,
            start=1
        ):

            c = ws.cell(
                row=row,
                column=col_idx,
                value=clean_value(value)
            )

            c.alignment = Alignment(
                vertical="top",
                wrap_text=True
            )

            # Imported/source data = green text
            c.font = Font(
                color="008000",
                size=9
            )

        row += 1

    return row + 2


# ============================================================
# COLLECT CLASSICAL CSV FILES
# ============================================================

records = []

for scenario, short_name in SCENARIOS:

    scenario_root = CLASSICAL_ROOT / scenario

    if not scenario_root.exists():
        print(
            f"WARNING: missing scenario folder: "
            f"{scenario_root}"
        )
        continue

    for csv_file in sorted(
        scenario_root.rglob("*.csv")
    ):

        relative = csv_file.relative_to(
            scenario_root
        )

        stage = (
            relative.parts[0]
            if relative.parts
            else ""
        )

        df = safe_read_csv(csv_file)

        records.append({
            "scenario": scenario,
            "short_name": short_name,
            "stage": stage,
            "file": csv_file,
            "relative": str(relative),
            "data": df,
        })


print()
print(f"Using package: {PACKAGE}")
print(f"Classical CSV tables found: {len(records)}")


# ============================================================
# CREATE WORKBOOK
# ============================================================

wb = Workbook()

default = wb.active
wb.remove(default)


# ============================================================
# 00 INDEX
# ============================================================

ws = wb.create_sheet("00_Index")

ws.sheet_view.showGridLines = False

ws.merge_cells("A1:H2")
ws["A1"] = (
    "Classical Population Pharmacokinetic "
    "Six-Scenario Appendix"
)
style_title(ws["A1"])

ws["A4"] = "Purpose"
ws["A4"].font = Font(
    bold=True,
    size=12,
    color=NAVY
)

ws["A5"] = (
    "This workbook consolidates classical PopPK "
    "model-development, diagnostic, NPDE, SCM/NLME "
    "candidate-refit, and final qualification evidence "
    "across the six synthetic validation scenarios. "
    "AI/ML results are intentionally excluded."
)

ws.merge_cells("A5:H7")
ws["A5"].alignment = Alignment(
    wrap_text=True,
    vertical="top"
)

ws["A9"] = "Source package"
ws["B9"] = str(PACKAGE)

ws["A10"] = "Classical data folder"
ws["B10"] = str(CLASSICAL_ROOT)

ws["A11"] = "Classical figure folder"
ws["B11"] = str(FIGURE_ROOT)

for cell in ["A9", "A10", "A11"]:
    ws[cell].font = Font(bold=True)

# Scenario overview

start = 14

headers = [
    "Scenario",
    "Model / IIV-RUV",
    "GOF / VPC",
    "NPDE",
    "SCM / NLME Refits",
    "Final Qualification",
    "Data Tab",
    "Figures Tab",
]

for col, header in enumerate(
    headers,
    start=1
):
    c = ws.cell(
        row=start,
        column=col,
        value=header
    )
    style_header(c)

for r_idx, (scenario, short) in enumerate(
    SCENARIOS,
    start=start + 1
):

    scenario_records = [
        r for r in records
        if r["scenario"] == scenario
    ]

    stages = {
        r["stage"]
        for r in scenario_records
    }

    values = [
        scenario,
        "Available"
        if any("Stage02" in x for x in stages)
        else "—",
        "Available"
        if any("Stage04" in x for x in stages)
        else "—",
        "Available"
        if any("Stage06" in x for x in stages)
        else "—",
        "Available"
        if any("Stage07" in x for x in stages)
        else "—",
        "Available"
        if any("Stage08" in x for x in stages)
        else "—",
        f"{short}_Data",
        f"{short}_Figures",
    ]

    for c_idx, value in enumerate(
        values,
        start=1
    ):
        c = ws.cell(
            row=r_idx,
            column=c_idx,
            value=value
        )

        c.alignment = Alignment(
            vertical="top",
            wrap_text=True
        )

        if value == "Available":
            c.fill = PatternFill(
                "solid",
                fgColor=GREEN
            )

ws.freeze_panes = "A15"
autofit(ws, 35)


# ============================================================
# 01 ALL CLASSICAL DATA
# ============================================================

ws = wb.create_sheet(
    "01_All_Classical_Data"
)

ws.sheet_view.showGridLines = False

ws.merge_cells("A1:Z2")
ws["A1"] = (
    "All Classical PopPK Results Across "
    "Six Validation Scenarios"
)
style_title(ws["A1"])

row = 4

for scenario, short_name in SCENARIOS:

    scenario_records = [
        r for r in records
        if r["scenario"] == scenario
    ]

    if not scenario_records:
        continue

    ws.merge_cells(
        start_row=row,
        start_column=1,
        end_row=row,
        end_column=15
    )

    c = ws.cell(
        row=row,
        column=1,
        value=scenario
    )

    c.font = Font(
        bold=True,
        size=14,
        color=WHITE
    )

    c.fill = PatternFill(
        "solid",
        fgColor=NAVY
    )

    row += 2

    for record in scenario_records:

        title = (
            f"{record['stage']} — "
            f"{record['file'].stem}"
        )

        row = write_dataframe(
            ws,
            record["data"],
            row,
            table_title=title,
            source=record["relative"]
        )

    row += 2

ws.freeze_panes = "A4"
autofit(ws, 35)


# ============================================================
# CROSS-SCENARIO STAGE SHEETS
# ============================================================

stage_tabs = [
    (
        "02_SCM_NLME_All",
        "Stage07",
        "SCM and NLME Candidate Refit Evidence"
    ),
    (
        "03_NPDE_All",
        "Stage06",
        "NPDE Evidence Across All Scenarios"
    ),
    (
        "04_Model_Select_All",
        "Stage02",
        "Model Selection / IIV-RUV Evidence"
    ),
    (
        "05_GOF_VPC_All",
        "Stage04",
        "GOF and VPC Evidence"
    ),
    (
        "06_Qualification_All",
        "Stage08",
        "Final Qualification Evidence"
    ),
]

for sheet_name, stage_keyword, title in stage_tabs:

    ws = wb.create_sheet(sheet_name)
    ws.sheet_view.showGridLines = False

    ws.merge_cells("A1:Z2")
    ws["A1"] = title
    style_title(ws["A1"])

    row = 4

    for scenario, short_name in SCENARIOS:

        subset = [
            r for r in records
            if r["scenario"] == scenario
            and stage_keyword in r["stage"]
        ]

        if not subset:
            continue

        ws.merge_cells(
            start_row=row,
            start_column=1,
            end_row=row,
            end_column=15
        )

        c = ws.cell(
            row=row,
            column=1,
            value=scenario
        )

        c.font = Font(
            bold=True,
            size=13,
            color=WHITE
        )

        c.fill = PatternFill(
            "solid",
            fgColor=NAVY
        )

        row += 2

        for record in subset:

            row = write_dataframe(
                ws,
                record["data"],
                row,
                table_title=record["file"].stem,
                source=record["relative"]
            )

        row += 2

    ws.freeze_panes = "A4"
    autofit(ws, 35)


# ============================================================
# SCENARIO DATA SHEETS
# ============================================================

for scenario, short_name in SCENARIOS:

    ws = wb.create_sheet(
        f"{short_name}_Data"
    )

    ws.sheet_view.showGridLines = False

    ws.merge_cells("A1:Z2")

    ws["A1"] = (
        f"{scenario}: Complete Classical PopPK Evidence"
    )

    style_title(ws["A1"])

    row = 4

    scenario_records = [
        r for r in records
        if r["scenario"] == scenario
    ]

    for record in scenario_records:

        title = (
            f"{record['stage']} — "
            f"{record['file'].stem}"
        )

        row = write_dataframe(
            ws,
            record["data"],
            row,
            table_title=title,
            source=record["relative"]
        )

    ws.freeze_panes = "A4"
    autofit(ws, 35)


# ============================================================
# FIGURE SHEETS
# ============================================================

SUPPORTED_IMAGE_TYPES = {
    ".png",
    ".jpg",
    ".jpeg",
}

for scenario, short_name in SCENARIOS:

    ws = wb.create_sheet(
        f"{short_name}_Figures"
    )

    ws.sheet_view.showGridLines = False

    ws.merge_cells("A1:L2")

    ws["A1"] = (
        f"{scenario}: Classical PopPK Figures"
    )

    style_title(ws["A1"])

    scenario_figure_root = (
        FIGURE_ROOT /
        scenario
    )

    if not scenario_figure_root.exists():

        ws["A4"] = (
            "No classical figure directory found."
        )
        continue

    all_files = sorted([
        p for p in scenario_figure_root.rglob("*")
        if p.is_file()
    ])

    images = [
        p for p in all_files
        if p.suffix.lower()
        in SUPPORTED_IMAGE_TYPES
    ]

    pdfs = [
        p for p in all_files
        if p.suffix.lower() == ".pdf"
    ]

    row = 4

    if not images:

        ws.cell(
            row=row,
            column=1,
            value=(
                "No PNG/JPG figures were found "
                "for embedding."
            )
        )

        row += 2

    for image_path in images:

        relative = image_path.relative_to(
            scenario_figure_root
        )

        # Figure title
        ws.merge_cells(
            start_row=row,
            start_column=1,
            end_row=row,
            end_column=12
        )

        title_cell = ws.cell(
            row=row,
            column=1,
            value=str(relative)
        )

        style_section(title_cell)

        row += 1

        try:
            img = XLImage(
                str(image_path)
            )

            # Keep aspect ratio while limiting size.
            max_width = 900

            if img.width > max_width:
                ratio = max_width / img.width
                img.width = int(
                    img.width * ratio
                )
                img.height = int(
                    img.height * ratio
                )

            anchor = f"A{row}"

            ws.add_image(
                img,
                anchor
            )

            # Approximate rows required by image.
            row_height_px = max(
                img.height,
                300
            )

            rows_needed = int(
                row_height_px / 18
            ) + 3

            row += rows_needed

        except Exception as e:

            ws.cell(
                row=row,
                column=1,
                value=(
                    f"Could not embed figure: "
                    f"{image_path.name} — {e}"
                )
            )

            row += 2

        row += 2

    if pdfs:

        ws.merge_cells(
            start_row=row,
            start_column=1,
            end_row=row,
            end_column=12
        )

        c = ws.cell(
            row=row,
            column=1,
            value=(
                "Additional PDF figure files "
                "(listed but not embedded)"
            )
        )

        style_section(c)

        row += 1

        for pdf_path in pdfs:

            ws.cell(
                row=row,
                column=1,
                value=str(
                    pdf_path.relative_to(
                        scenario_figure_root
                    )
                )
            )

            row += 1

    for col in range(1, 13):
        ws.column_dimensions[
            get_column_letter(col)
        ].width = 15


# ============================================================
# TABLE INVENTORY
# ============================================================

ws = wb.create_sheet(
    "Table_Inventory"
)

ws.sheet_view.showGridLines = False

ws.merge_cells("A1:F2")
ws["A1"] = "Classical PopPK Source Table Inventory"
style_title(ws["A1"])

headers = [
    "Scenario",
    "Stage",
    "Source Table",
    "Rows",
    "Columns",
    "Relative Source Path",
]

for c_idx, header in enumerate(
    headers,
    start=1
):
    c = ws.cell(
        row=4,
        column=c_idx,
        value=header
    )
    style_header(c)

row = 5

for record in records:

    df = record["data"]

    values = [
        record["scenario"],
        record["stage"],
        record["file"].name,
        len(df),
        len(df.columns),
        record["relative"],
    ]

    for c_idx, value in enumerate(
        values,
        start=1
    ):
        ws.cell(
            row=row,
            column=c_idx,
            value=value
        )

    row += 1

ws.freeze_panes = "A5"
ws.auto_filter.ref = f"A4:F{row-1}"
autofit(ws, 50)


# ============================================================
# FINAL WORKBOOK SETTINGS
# ============================================================

for ws in wb.worksheets:

    ws.sheet_properties.pageSetUpPr.fitToPage = True

    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 0

    ws.page_margins.left = 0.25
    ws.page_margins.right = 0.25
    ws.page_margins.top = 0.5
    ws.page_margins.bottom = 0.5

    ws.sheet_view.zoomScale = 85


# ============================================================
# SAVE
# ============================================================

wb.save(OUTPUT)

shutil.copy2(
    OUTPUT,
    EASY_OUTPUT
)

print()
print("=" * 72)
print("CLASSICAL POPPK APPENDIX WORKBOOK COMPLETE")
print("=" * 72)

print("\nSource package:")
print(PACKAGE)

print("\nWorkbook inside package:")
print(OUTPUT)

print("\nEasy-download copy:")
print(EASY_OUTPUT)

print("\nSheets created:")
for ws in wb.worksheets:
    print(f"  - {ws.title}")

print()
print("Done.")
print("=" * 72)
