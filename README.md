# Tractor_Case-Control_Paper
 
This repository contains the data and analysis code accompanying the paper:

**Are agricultural tractors at high risk of overturning on roads in India? A case-control study**

Nicole Reed<sup>1</sup>, Rahul Goel<sup>2</sup>, Adarsh Kumar<sup>3</sup>, Geetam Tiwari<sup>2</sup>, Girish Agrawal<sup>2</sup>, Brice Batomen<sup>4</sup>, and Kavi Bhalla<sup>1</sup>

<sup>1</sup> Public Health Sciences, University of Chicago, Chicago, IL, USA  
<sup>2</sup> Transportation Research and Injury Prevention Center, Indian Institute of Technology Delhi, India  
<sup>3</sup> Indian Agricultural Research Institute, New Delhi, India  
<sup>4</sup> Dalla Lana School of Public Health, University of Toronto, Canada

**Corresponding author:** Kavi Bhalla, PhD, Public Health Sciences, University of Chicago, 5841 S. Maryland Ave., Rm. W-256, MC2000, Chicago, IL 60637, USA. Email: kavibhalla@gmail.com

## Contents

- `tractor_sample_data.CSV`: one row per case or control entry, with the variables relevent for analysis listed below. This is a random sample of crashes that met the case inclusion critera. The full crash database is available from https://sites.google.com/view/roadcrashesindia/home
- `CaseControlTractorStudy.R`: R script that reproduces the analyses and results reported in the paper using the CSV file above.

## Data dictionary

| Variable | Description |
|----------|-------------|
| Group        | Indicates whether the entry is a case or a control |  
| Vehicle Type | Indicates the type of vehicle  | 
| Latitude     | Latitude of the case location  |  
| Longitude    | Longitude of the case location |  


## How to reproduce the analysis

1. Download both files into the same folder.
2. Open `CaseControlTractorStudy.R` and set the working directory to that folder.
3. Run the script.  

 
## License

[Data: CC BY 4.0. Code: MIT.] See the LICENSE file.
