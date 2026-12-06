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

Install R and RStudio, open the app's main R file, and select **Run App**. The application checks for and installs required packages at startup. See the [User Manual](help.html) for data requirements and workflow details.

## Project Overview

The LMF project identifies and develops high-yielding, nutritious, drought-tolerant forages that can also help reduce livestock methane emissions. Learn more on the [project website](https://alliancebioversityciat.org/projects/low-methane-forages-lmf).

<p align="center">
  <img src="assets/lmf-general-illustration.png" alt="Overview of the Low-Methane Forages project" width="100%">
</p>
