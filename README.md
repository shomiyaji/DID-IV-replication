## Data Access

This repository contains the replication code for the paper:

**"Instrumented Difference-in-Differences with Heterogeneous Treatment Effects"**

The original data used in our empirical application come from:

Oreopoulos (2006),  
*"Estimating Average and Local Average Treatment Effects of Education when Compulsory Schooling Laws Really Matter"*,  
*American Economic Review*, https://www.aeaweb.org/articles?id=10.1257/000282806776157641

Due to copyright restrictions, the original dataset cannot be redistributed via this repository.

### How to obtain the data:

1. Visit the AEA website for the above article:  
   https://www.aeaweb.org/articles?id=10.1257/000282806776157641

2. Scroll down to the **"Replication Package"** section and download the ZIP file containing the data and code.

3. Extract the ZIP file. It will contain several files (e.g., `.dta`, `.do`, `.txt`).

4. Create a new folder named: oreopolous

5. Move all the extracted files into the `oreopoulos` folder.

6. Place the entire `oreopoulos` folder into the following directory in this repository:input/

### Running the code

The analysis scripts in the `code/` directory assume that the original data and supporting files are located in `input/oreopoulos/`.

