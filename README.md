# Marine tetrapods in Brazil: a state-of-the-art literature review 

This repo hosts code to summarise data from a literature review aimed at gathering all peer-reviewed, published information on marine tetrapods (sea turtles, seabirds, and marine mammals) in Brazil, across all disciplines and subjects. This effort is part of the *Instituto Nacional de Ciência e Tecnologia da Biodiversidade da Amazônia Azul* ([INCT-BAA](https://www.bioamazoniaazul.com/en); 'Biodiversity of the Blue Amazon').

The synthesis reveals patterns of diversity, the most commonly reported threats, and characterises research efforts in studies of marine tetrapods, becoming the first macroscale baseline to support environmental licensing, marine spatial planning, mitigation efforts, and research funding nationally.

# Structure

Scripts used to clean and process the data are stored in `scripts/`; they are named using numbers as prefix, indicating the order to run them. Raw data was omitted for brevity, but scripts are stored here for transparency.

All data needed to *reproduce* the analyses are stored in `data-processed/` and `data-spatial/`, and you only need to run script `scripts/03_data-analysis-paper.R`.

# Citation

If you use any data from `data-processed/` or use any `scripts/` as the basis for your own analysis, please cite the following paper:

Nicholas W. Daudt; Maite Arangüena-Proaño; Lara C. Lopes; Fernanda C. S. Rochinski; Soraia M. G. Lopes; Genyffer C. Troina; Fernanda C. L. Valls; Júlia E. Ribeiro; Silvina Botta; Renata S. Sousa-Lima; Juliana Di Tullio; Tatiana L. Bisi; José Lailson Brito Jr.; Artur Andriolo; William J. Rayment; Danielle S. Monteiro; Leandro Bugoni; Alexandre F. Azevedo; Manuela Bassoi; Eduardo R. Secchi. (*under review*). **A synthesis on diversity patterns, threats and research gaps of sea turtles, seabirds, and marine mammals in Brazil**. *Anais da Academia Brasileira de Ciências*.