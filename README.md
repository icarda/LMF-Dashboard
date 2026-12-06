<table>
  <tr>
    <td><img src="assets/lmf-logo.png" alt="Low-Methane Forages project logo" width="180"></td>
    <td>
      <h1>LMF Selection Index Dashboard</h1>
      <p>An R Shiny application for analyzing forage accessions evaluated by the Low-Methane Forages (LMF) project. It supports accession ranking using methane intensity and digestibility data, aggregating with either BLUEs or arithmetic means.</p>
      <p><a href="https://alliancebioversityciat.org/projects/low-methane-forages-lmf" target="_blank">LMF Project Website</a></p>
    </td>
  </tr>
</table>

## Dashboard Screenshots

<table>
  <tr>
    <td align="center"><img src="assets/screenshot_1.png" alt="Dashboard interface" width="100%"></td>
    <td align="center"><img src="assets/screenshot_2.png" alt="Dashboard diagnostics" width="100%"></td>
  </tr>
  <tr>
    <td align="center">Dashboard interface</td>
    <td align="center">Diagnostics and outlier detection</td>
  </tr>
</table>

## Main Features

- Import CSV or Excel trial data and map the required columns.
- Calculate accession estimates using BLUEs or arithmetic means.
- Classify accessions and calculate scores across five selection approaches.
- Review interactive plots, diagnostics, trial connectivity, and potential outliers.
- Export ranked results and diagnostics to a multi-sheet Excel workbook.

## Run the Application

Use the [online dashboard](http://54.185.84.63:3838/lmf/) directly in your browser, or run it locally by installing R and RStudio, opening the app.R file, and selecting **Run App**. The application checks for and installs required packages at startup. See the [User Manual](http://54.185.84.63:3838/lmf/help.html) for data requirements and workflow details.

## Project Overview

The project aims to identify and/or develop high-yielding, nutritive, and drought-tolerant forages that not only improve animal productivity but also decrease enteric methane (CH4) emissions due to enrichment with certain plant compounds that exhibit anti-methanogenic properties. Specifically, the project aims to (i) screen existing forages from CGIAR Genebanks for low-methane production; and (ii) identify accessions/cultivars with significant levels of anti-methanogenic compounds (AMCs) that lower CH4 production. Learn more on the [project website](https://alliancebioversityciat.org/projects/low-methane-forages-lmf).

<p align="center">
  <img src="assets/lmf-general-illustration.png" alt="Overview of the Low-Methane Forages project" width="100%">
</p>
