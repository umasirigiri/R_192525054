# Integrated R Data Representation Framework: Smart Agriculture and Crop Monitoring

**Name:** S. Uma  
**Register No:** 192525054

## Files
- `Smart_Agriculture_Assignment_192525054.docx`: Task 1 and Task 2 write-up
- `smart_agriculture.R`: R program (base R only)

## Task 1: Platform enquiry and data architecture blueprint
Stakeholder enquiry questions, requirements and a five-layer blueprint (sources, ingestion, core representation, validation, analysis). Each entity is mapped to an R structure in the `blueprint` data frame.

## Task 2: Farm and field core data representation
- `farm`: S3 class built on a named list, with `print` and `summary` methods
- `fields`: data frame with typed columns and factors for soil type and crop
- `readings`: time-stamped sensor data with range checks
- `moisture_grid`: matrix of fields by dates

## How to run
```
Rscript smart_agriculture.R
```
