# Data-loading applications

`Parser` loads football-data.co.uk CSV files into SQL Server; `ELOParser` loads
ClubElo ratings for every team already in the database. Source only: the
original solution, binaries and packages are in `../Archive-2019/Applications.rar`.

    dotnet run --project Parser    -- <folder with one sub-folder per country>
    dotnet run --project ELOParser

The connection string is read from the `THESIS_DB` environment variable and
defaults to a local SQL Express instance. Sub-folders must contain the country
name (England, Italy, Germany, Spain, France) and each file name must contain
its season as `2016-2017`, as in 2019. Create the database with
`../DatabaseScript.sql` first; `hist.ExportModel` then returns a model file.

The R pipeline in `../R` does not need any of this: it goes straight from the
CSV files to the model files.
