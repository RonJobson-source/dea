from docx import Document
from docx.shared import Pt, RGBColor
from docx.enum.text import WD_PARAGRAPH_ALIGNMENT

# Create a new Document
doc = Document()

# Add title
title = doc.add_heading('PS01 - PGA Display Selection', 0)
title.alignment = WD_PARAGRAPH_ALIGNMENT.CENTER

# Add Purpose section
doc.add_heading('Purpose', 1)
purpose = doc.add_paragraph(
    'This program displays all lines with PGA (Partner Government Agency) data for customs/import-export shipments.'
)

# Add Environment section
doc.add_heading('Environment', 1)
env_items = [
    'CICS transaction processing program',
    'Uses Datacom database',
    'Written by Ryan Brooks in July 2016',
    'Last modified 11/26/25 for filer code changes'
]
for item in env_items:
    doc.add_paragraph(item, style='List Bullet')

# Add Main Functionality section
doc.add_heading('Main Functionality', 1)

# 1. Display PGA Data
doc.add_heading('1. Display PGA Data', 2)
doc.add_paragraph(
    'Retrieves and displays all Partner Government Agency records associated with a specific entry/shipment number'
)

# 2. Multiple Agency Support
doc.add_heading('2. Multiple Agency Support', 2)
doc.add_paragraph('Handles data from numerous PGAs, including:')

agencies = [
    'FDA (Food and Drug Administration) - Q19',
    'TTB (Alcohol and Tobacco Tax and Trade Bureau) - Q20',
    'APHIS (Animal and Plant Health Inspection Service) - Q21',
    'DEA (Drug Enforcement Administration) - Q37',
    'FWS (Fish and Wildlife Service) - Q35',
    'NMFS (National Marine Fisheries Service) - Q45, Q47',
    'EPA (Environmental Protection Agency) - Q48',
    'CPSC (Consumer Product Safety Commission) - Q50',
    'And many others (Q01, Q07, Q08, Q10, Q15, Q16, Q29-Q33, Q39, Q46)'
]
for agency in agencies:
    doc.add_paragraph(agency, style='List Bullet')

# 3. User Navigation
doc.add_heading('3. User Navigation', 2)
doc.add_paragraph('Allows users to:')

nav_items = [
    'View paginated lists of PGA requirements',
    'Select specific PGA records for detailed viewing/editing',
    'Transfer control to specialized "EZ" series programs (EZ11, EZ29, etc.) for specific agency processing'
]
for item in nav_items:
    doc.add_paragraph(item, style='List Bullet')

# 4. Data Management
doc.add_heading('4. Data Management', 2)

data_mgmt_items = [
    'Builds queues (PSMP) to manage display data',
    'Reads from multiple database tables (CIC, CIL, CIT, CPR, TRI, SEA, PC1, PC2, etc.)',
    'Handles both display and edit modes'
]
for item in data_mgmt_items:
    doc.add_paragraph(item, style='List Bullet')

# Add summary paragraph
doc.add_paragraph()
summary = doc.add_paragraph(
    'This is a central navigation/selection program in what appears to be a larger customs entry processing system.'
)
summary_format = summary.runs[0]
summary_format.italic = True

# Save the document
doc.save('PS01-documentation.docx')
print('Document created successfully: PS01-documentation.docx')
