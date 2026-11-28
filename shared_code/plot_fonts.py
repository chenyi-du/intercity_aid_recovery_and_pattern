"""Manuscript fonts and export settings."""
import matplotlib as mpl
from matplotlib import font_manager

family = "Arial" if "Arial" in font_manager.fontManager.get_font_names() else "DejaVu Sans"
mpl.rcParams.update({
    "font.family": list(dict.fromkeys([family, "DejaVu Sans"])),
    "font.size": 6, "axes.labelsize": 6, "xtick.labelsize": 6, "ytick.labelsize": 6,
    "legend.fontsize": 6, "legend.title_fontsize": 6, "mathtext.fontset": "dejavusans",
    "svg.fonttype": "none", "pdf.fonttype": 42,
})
