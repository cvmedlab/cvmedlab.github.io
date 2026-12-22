-- Add text to previously rendered tutorial figures without rerunning private-data analyses.
-- Prefer any caption or alternative supplied by a future tutorial revision.
local descriptions = {
  ["T1FU_plot-1.png"] = "First follow-up after treatment initiation. By one year, about 49% of Medicaid patients and 31% of Medicare patients had a follow-up visit.",
  ["T2FU_plot-1.png"] = "Among patients who returned once, second visits accumulated at similar rates initially. By one year, the curves reached about 74% for Medicaid and 82% for Medicare.",
  ["labdocs_forestplot1.png"] = "The Subgroup column indents No and Yes under History of ESA use, and White, Black and Others under Race.",
  ["forestplot-1.png"] = "Subgroup hazard ratios for major cardiovascular events. Estimates range from 0.89 to 1.01. The table lists confidence intervals and interaction tests.",
  ["combined-1.png"] = "Two stacked example forest plots for major cardiovascular events and all-cause death use the same illustrative subgroup estimates and confidence intervals."
}

function Image(img)
  local text = descriptions[img.src:match("[^/]+$")]
  if text and #img.caption == 0 and not img.attributes["fig-alt"] and not img.attributes["alt"] then
    img.attributes["fig-alt"] = text
    return img
  end
end
