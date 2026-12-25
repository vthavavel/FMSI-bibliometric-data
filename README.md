# Foundation Models for Spatial Intelligence: Bibliometric Dataset

Data and materials supporting the manuscript:

> **Foundation Models for Spatial Intelligence: A Bibliometric Analysis of Emerging Trends, Research Challenges, and Future Directions**
> Submitted to *Big Data and Computing Visions* (Manuscript ID: BDCV-2609-1392, revised version).

## Data source

- **Databases:** Web of Science Core Collection and Scopus
- **Retrieval date:** 3 November 2026
- **Publication period:** 2020–2026
- **Final dataset:** 604 publications (after deduplication and screening; see Section 3 of the manuscript)

**Search expressions**

```
Web of Science:
TS=("foundation model*" AND (spatial* OR geospatial* OR "3D" OR "remote sensing" OR "earth observation"))

Scopus:
TITLE-ABS-KEY("foundation model*" AND (spatial* OR geospatial* OR "3D" OR "remote sensing" OR "earth observation"))
```

## Files

| File | Description |
|---|---|
| `FMSI_Data.csv` | Bibliographic metadata of the 604 included publications: Authors, Title, Year, Source title, Cited by, DOI, Affiliations, Author Keywords |
| `stopwords.txt` | Biblioshiny stop-word list used to remove generic and uninformative keywords |
| `synonyms.txt` | Biblioshiny synonym list used to merge equivalent keywords |
| `thesaurus_keywords.txt` | VOSviewer thesaurus used to standardize author keywords (synonyms, abbreviations, singular–plural forms) and remove generic terms |
| `thesaurus_countries.txt` | VOSviewer thesaurus used to standardize country names |
| `Table_S1_search_sensitivity.csv` | Benchmark publications used for the search-sensitivity assessment and their retrieval status |

## Notes

- **Author Keywords** are provided as originally recorded. Keyword standardization can be reproduced by applying `stopwords.txt` and `synonyms.txt` in Biblioshiny and `thesaurus_keywords.txt` in VOSviewer.
- **Cited by** values reflect citation counts at the retrieval date and will change over time.
- **Abstracts, cited references, and database-generated keywords are not included** in accordance with the licensing conditions of Web of Science and Scopus. These fields can be retrieved by users with database access using the DOIs and the search expressions above.
- 49 publications have no DOI recorded in the source databases.

## Software

- Bibliometrix/Biblioshiny (R package), version 5.5.0
- VOSviewer, version 1.6.20
- R, version 4.6.1

The analyses were performed in Biblioshiny and VOSviewer using the settings reported in Tables 6 and 7 of the manuscript, together with the thesaurus files provided here.

## Version

- **v1.0**: Materials corresponding to the revised manuscript.

## Citation

If you use these materials, please cite the associated article (citation details to be added upon publication).
