# EU Habitats Directive Article 17 Reporting - R Scripts

This repository contains R scripts for processing and analyzing data related to the EU Habitats Directive Article 17 reporting requirements. The scripts focus on species and habitat distribution mapping, database operations, and coherence analysis for biogeographical regions in Italy.

## Repository Structure

### `dhreportdb/`
Database interaction scripts for Article 17 reporting data extraction and processing:
- `db_art17_Species.R` - Species population data extraction
- `db_art17_natura2000_sp.R` - Natura 2000 sites and species relationships
- `db_art17_pressures_threats_*.R` - Pressures and threats analysis
- `db_art17_structure_functions.R` - Habitat structure and functions
- `db_art17_population.R` - Population data processing

### `dhreportmap/`
Spatial analysis and mapping workflows organized by phases:

#### Sequential Workflow Phases:
- **`phase1/`** - Initial map exports per region (fauna, flora)
- **`phase2/`** - Version 4-5 map processing (fauna, flora, habitat, marine)
- **`phase3/`** - Final export maps (fauna, flora, habitat, marine)

#### Analysis and Quality Control:
- **`analyses_coherence/`** - Regional biogeographical coherence verification
- **`analyses_other/`** - Quantitative analyses, statistics, and reporting
- **`map_export_reportnet3/`** - ReportNet 3 platform exports
- **`concertation/`** - Post-consultation map upload workflows
- **`DBnatura2000/`** - Natura 2000 database operations

## 🛠️ Setup and Configuration

### Prerequisites
Install required R packages:
```r
install.packages(c("RPostgreSQL", "dplyr", "sf", "readxl", "writexl",
                   "DBI", "tidyr", "stringr", "purrr"))
```

### Database Configuration
Before running any scripts, configure your PostgreSQL connection by replacing placeholders in the script files:

```r
dbname <- "your_database_name"        # Replace "replace_with_dbname"
host <- "your_host_address"           # Replace "replace_with_host"
port <- "your_port_number"            # Replace "replace_with_port"
user <- "your_username"               # Replace "replace_with_username"
password <- "your_password"           # Replace "replace_with_password"
```

### Data Directory Structure
Scripts expect data files in the `./data/` directory. Create the following structure:
```
./data/
├── Checklist/
│   └── Art 17 checklist_v1.3_complete_2019-2024.xlsx
├── Mappe_Distribuzione_per_Regione/
├── Rete Natura 2000/
└── _Raccolta Dati V Report/
```

## Biogeographical Regions

Scripts process data for three Italian biogeographical regions:
- **ALP** - Alpine
- **CON** - Continental
- **MED** - Mediterranean

Combined regions (e.g., "ALPMED", "MMED") are also supported.

## Workflow Patterns

1. **Database Connection**: Establish PostgreSQL connection
2. **Data Extraction**: Query specific tables using SQL
3. **Spatial Processing**: Load and manipulate spatial data using `sf`
4. **Data Transformation**: Combine datasets using `dplyr`
5. **Export**: Save results as Excel files or shapefiles
6. **Cleanup**: Disconnect from database

## Usage

### Running Individual Scripts
```r
# In R console or RStudio
source("dhreportdb/db_art17_Species.R")

# Or from command line
Rscript dhreportdb/db_art17_Species.R
```

### Key Workflow Scripts
- **Phase 1**: `export_maps_per_region_*` - Initial map generation by region
- **Phase 2**: `phase2_maps_v4_*`, `phase2_maps_v5_*`, `create_column_sintesi2.R` - Map processing and synthesis
- **Phase 3**: `phase3_maps_export_*` - Final export workflows

### Sequential Workflow
Run phase scripts in order:
1. Execute `phase1/` scripts for initial processing
2. Run `phase2/` scripts for intermediate analysis
3. Complete with `phase3/` scripts for final exports

## Important Notes

- Scripts are designed to run sequentially within each phase directory
- Maintain consistency with existing file paths and database connections
- Output formats include Excel files (.xlsx) and GeoPackage files (.gpkg)
- All scripts include database disconnection cleanup

## Output Files

- **Excel exports**: Analysis results and data tables
- **GeoPackage files**: Spatial distribution maps
- **Regional summaries**: Data broken down by administrative regions

## Troubleshooting

- Ensure all R package dependencies are installed
- Verify database connection parameters
- Check that required data files exist in the `./data/` directory
- Confirm spatial data files have correct coordinate reference system (CRS)

## File Conventions

- Database scripts: `db_art17_*.R`
- Phase processing: `phase*_maps_*.R`
- Export utilities: `*export*.R`
- Analysis scripts: Descriptive English names in `analyses_*/` directories
- Utility scripts: `harmonize_*.R`, `upload_*.R`, `verify_*.R`