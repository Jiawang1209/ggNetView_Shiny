"""Regenerate the empty native Word template from the repository root.
Only needed to edit the styles. The Shiny app uses the bundled DOCX.
"""
from pathlib import Path
from docx import Document
from docx.shared import Inches, Pt, RGBColor
from docx.enum.style import WD_STYLE_TYPE
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_TAB_ALIGNMENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

doc = Document()
doc.settings.element.find(qn("w:zoom")).set(qn("w:percent"), "100")
section = doc.sections[0]
section.page_width, section.page_height = Inches(8.5), Inches(11)
section.left_margin = section.right_margin = Inches(1)
section.top_margin = section.bottom_margin = Inches(1)
section.header_distance = section.footer_distance = Inches(0.48)

def style(name, size, bold=False, color="181818", top=0, after=5, keep=False, height=17.7):
    s = (doc.styles[name] if name in doc.styles
         else doc.styles.add_style(name, WD_STYLE_TYPE.PARAGRAPH))
    if name != "Normal":
        s.base_style = doc.styles["Normal"]
    s.font.name = "Times New Roman"
    s.font.bold, s.font.size, s.font.color.rgb = bold, Pt(size), RGBColor.from_string(color)
    s.font.italic = s.font.underline = False
    fmt = s.paragraph_format
    fmt.space_before, fmt.space_after = Pt(top), Pt(after)
    fmt.line_spacing = Pt(height) if height else 1.0
    fmt.keep_with_next, fmt.keep_together = keep, keep
    fmt.widow_control = True
    for el in s.element.xpath(".//w:pBdr|.//w:spacing[@w:val]"):
        el.getparent().remove(el)
    f = s.element.get_or_add_rPr().rFonts
    for key in list(f.attrib):
        if "theme" in key.lower():
            del f.attrib[key]
    f.set(qn("w:eastAsia"), "宋体")
    f.set(qn("w:cs"), "Times New Roman")
    return s

style("Normal", 12)
style("Title", 19, True, "171219", after=9, keep=True, height=26)
style("Heading 1", 16, True, "171219", after=8, keep=True, height=23)
style("Heading 2", 13, True, "171219", top=7, keep=True, height=18.5)
style("ReportMethod", 12, after=4, keep=True)
style("ReportMeta", 10, color="554C56", height=15)
style("ReportSource", 10.5, color="554C56", after=6, keep=True, height=15.5)
style("ReportNote", 10.5, color="514B55", top=3, after=4, height=15.5)
style("ReportCaption", 11, True, "155E56", 5, 5, True, 15.8)
style("ReportFigure", 11, after=4, height=None).paragraph_format.alignment = WD_ALIGN_PARAGRAPH.CENTER
style("ReportTopic", 10.5, True, "941263", keep=True, height=15).paragraph_format.page_break_before = True
style("ReportLabel", 10.5, True, "941263", keep=True, height=15)
style("ReportFooter", 9.5, color="69616A", after=0, height=14)
for par in (section.header.paragraphs[0], section.footer.paragraphs[0]):
    par.style = "ReportFooter"
    par.paragraph_format.tab_stops.add_tab_stop(Inches(6.46), WD_TAB_ALIGNMENT.RIGHT)

def field(par, name):
    node = OxmlElement("w:fldSimple")
    node.set(qn("w:instr"), name)
    par._p.append(node)

header = section.header.paragraphs[0]
brand = header.add_run("ggNetView")
brand.font.size = Pt(11)
brand.font.bold = True
brand.font.color.rgb = RGBColor.from_string("9D176C")
header.add_run("\t网络分析工作台")
footer = section.footer.paragraphs[0]
footer.add_run("ggNetView　分析报告\t")
field(footer, "PAGE")
footer.add_run("  /  ")
field(footer, "NUMPAGES")
doc.core_properties.author = "ggNetView"
doc.core_properties.comments = ""
doc.core_properties.title = "网络分析报告"
doc.save(Path("inst/app/report-template.docx"))
