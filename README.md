# PS_545

Data project for Political Science 545: Replication, Specification, and Diagnosis

The raw data file FairHousing.dta is not included in this repository because it exceeds GitHub's file-size limits.

Source:  "The Geography of Inequality: How Land Use Regulation Produces Segregation" Jessica Trounstine replication archive, Harvard Dataverse. <https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/5MAQC2>

Place the downloaded FairHousing.dta file in: data/raw

Place the master.do in: docs (if cloning the repository, this step is complete)

The replication process is for TABLE 2. Effect of Land Use Change on City Whiteness, 1968–2011

Run script 01_clean to produce a clean csv of the variables used in the modles for Table 2

Run script 02_replication to produce an R replication of the author's two models for Table 2

Run script 03_dag to produce a DAG of the author's theoretical argument

Run script 04_specification to run a new model that removes two variables: home value and percent renter

Run script 05_diagnosis to whether the data support the DAG

The diagnoses.html provides a full analysis of the replication with the specification.
