# Render pages one at a time (faster than rendering the whole site).
# Note: pages only pick up changes to _quarto.yml (e.g. the navbar menu) when they are re-rendered.

# Main pages
system("quarto render index.qmd")
system("quarto render research.qmd")
system("quarto render methods.qmd")
#system("quarto render singapore.qmd")
system("quarto render gue.qmd")

# Teaching: AI for sustainability science (ai-for-ecologists)
system("quarto render ai-for-ecologists/index.qmd")
system("quarto render ai-for-ecologists/session-1-started.qmd")
#system("quarto render ai-for-ecologists/session-2-llms.qmd") # SLOWEST: runs code. Uncomment only when needed
system("quarto render ai-for-ecologists/session-3-chatbots.qmd")
system("quarto render ai-for-ecologists/session-4-chatbots-continued.qmd")

# Teaching: AI for Sustainable Futures (SUSS NCO106)
system("quarto render ai-sustainable-futures/index.qmd")
system("quarto render ai-sustainable-futures/ai-footprint.qmd")
