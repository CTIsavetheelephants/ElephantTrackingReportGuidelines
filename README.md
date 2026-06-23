# Elephant Tracking Report Guidelines
> This is a repository for R code for generating elephant tracking reports and a step-by-step guide on what analyses and maps are suggested for monthly, quarterly, annual, and final reports. Below outlines these suggestions at a glance and in detail. Code is currently only provided for the marked items in the table below.
>
### Why is this important?
> Attaching tracking collars to wild elephants is challenging, expensive and risky for both elephants and the collaring teams. It's vital that any investment in such activities results in a genuine contribution to elephant science and/or helps with management solutions. We also have an ethical responsibility to ensure that the data are both saved for prosperity and used/analysed to ensure the risk and investment is justified. To meet this need, project partners and elephant tracking professionals require knowledge of/access to guidelines and recommendations for how to analyse elephant tracking data for each different reporting stage - monthly, quarterly, annual, and final reports - that may be required to meet funding obligations. 

### Instructions:
> **Download all scripts. You only need to run Mapbook_combining_MAPs.R as it sources all other scripts. If you run into errors on that, please go directly to the source code and run them line by line to find the cause.
> 
## Reporting Items at a Glance  
> The table below itemises the 12 maps and summary tables used to visualise and examine elephant tracking data at each of four typical reporting stages. All of these items are described in detail in the next section.


![alt text](ReportingAtaGlance.jpg "Reporting At A Glance")

## Detailed Description of Reporting Items  
Below provides detailed descriptions of each reporting item outlined in the table above.
> > 
**TABLE DOCUMENTING TOTAL NUMBER OF FIXES, DURATION, NUMBER OF INDIVIDUALS**
> **Description:** A table summarising the number of GPS fixes and time period of data recorded for each individual.
> 
> **Importance:** This helps illustrate the size and length of the study as well as its overall impact in informing conservation. Small studies may have outsized impacts on conservation depending on the study area. They may also help funders see a need for continued/additional funding.
> 
> **Presentation:** The number of rows in the table should correspond to the number of individuals. There should be a columns for the individual name/id, number of GPS fixes, collar deployment date, first date examined in the report (called “start of reporting period”; will be different from deployment date for all but final reports), last date examined in the report (called “end of reporting period”), and number of days examined in report.
>
**MAP OF CURRENT VS HISTORICAL TRACKS**
> **Description:** The map contains all elephant tracks for the period of interest (month, quarter, year) overlaid on top of the tracks from the entire preceding period pooled together. The goal is to show all tracks, but to highlight those from the period of interest.
> 
> **Importance:** This helps us understand seasonal and annual variation in movement patterns and space use of elephants in the study area. These results can potentially paint a clearer picture or help generate hypotheses about how elephants respond to changes in climate, human activity, and variation in resources.
> 
> **Presentation:** All GPS fixes from each individual are converted into lines (i.e., tracks), where each track connects each pair of consecutive GPS fixes. Current tracks for the reporting period should be in a bright colour, with the older tracks in greyscale. All elephant tracks should be pooled together for this map. The background/basemap should provide information on topography, relevant boundaries (e.g. protected areas), and major rivers. The main purpose of this map is to aid with visualisation of areas that the collared animals have used outside of their known range from previous time periods. It is best applied to long-term studies, to look at potential for range expansion.
> 
> **Protocol:** Maps can be generated in GIS software or R. [Example R code can be found in this code repository](Code/historicalvscurrent_tracksMAP.R)
>
**POPULATION-LEVEL HEATMAP**
> **Description:** GPS fixes from all elephant collars are pooled together into a population-level heatmap, otherwise referred to as a point density map.
> 
> **Importance:** This map can be used to identify areas with a high intensity of use that may be critical to the conservation of elephant populations, as well as providing potentially valuable information for patrol routes and assessing the layout and configuration of protected areas.
> 
> **Presentation:** It is useful to produce two maps, one for each sex (if applicable), given known inter-sexual differences in ranging patterns. The colour palette should be a gradient where red (preferred) is the highest value indicating highest intensity of use (colour used for the lowest value is up to the user, but this is commonly a green or blue). The background map should provide information on topography, relevant boundaries, and major river/water sources.
> 
> **Protocol:** Maps can be generated in GIS software or R. [Example R code can be found in this code repository](Code/population_heatMAP.R)
>
**MAP OF INDIVIDUAL ELEPHANT TRACKS**
> **Description:** The map contains tracks from each individual elephant collar active during the period of interest.
> 
> **Importance:**  This map provides fine-scaled information for individual elephants, some of which may be of particular conservation concern. It can help identify animals that are at greater risk of being poached or are at greater risk of coming into conflict with local farmers and communities due to the location of their movements.
> 
> **Presentation:** All GPS fixes from each individual are converted into lines (i.e., tracks), where each track connects each pair of consecutive GPS fixes. Each individual’s tracks should be in a different colour for easy individual identification, possibly following the colour scheme in WildTracks. It is recommended that maps are subdivided by groups of elephants, in order to avoid too much overlap in tracks. Tracks are preferable to points, as they are easier to visualise. If possible, for reports covering more than one month, colour intensity should be adjusted to account for passing time - e.g. intensity or opacity increasing as the tracks become more recent. Day/Night differences can also be mapped by colour intensity if of interest. We recommend avoiding a single map per individual elephant in monthly and quarterly reports, as that would result in a very long report. In annual and final reports, individual elephants should each have a dedicated map, with indications of passing time.
> 
> **Protocol:** Maps can be generated in GIS software or R. [Example R code can be found in this code repository](Code/individual_elephant_tracksMAP.R)
> 
**ELEPHANT HOME RANGE MAPS**
> **Description:** A home range is defined as the area traversed by an individual in its normal activities of food gathering, mating, and caring for young. An individual’s home range can be estimated using GPS tracking data using several different approaches that differ in their statistical rigour and complexity. The most complex methods account for the autocorrelation inherent in GPS tracking data (i.e., an elephant's location at time x+1 depends on its location at time x) whereas the simpler methods assume that GPS locations are not dependent on one another. The consequence of using simpler methods is that the home range may be underestimated. Home ranges can also be estimated combining all tracked individuals - this would be referred to as a population-level home range map.
> 
> **Importance:** Depicts the total area used by an individual elephant across the entire study period and helps us understand how much space that animal needs over the long term. Home range maps are critical for assessing the layout and configuration of protected areas, as well as designing strategies to mitigate human-elephant conflict.
> 
> **Presentation:** Home ranges can be estimated using minimum convex polygons (simplest approach), Kernel Density Estimation, Autocorrelated Kernel Density Estimation, or elliptical time density (most complex approach). Home ranges are typically visualised as contours (e.g. the 50% and 95% contours of a KDE), representing the core area and broader range of an individual. KDE surfaces can also be used to show the relative intensity of use across an individual’s range — where GPS points are most concentrated — and are displayed as a continuous colour gradient rather than discrete contours. Both representations should have low enough opacity to appreciate underlying topography. Home range maps should be accompanied by a table outlining each individual’s home range size in square kilometres.
> 
> **Protocol:** Maps can be generated in GIS software, R, or Ecoscope. [Example R code can be found in this code repository](Code/utilization_distributionMAP.R)
>
**SEASONAL HOME RANGE MAPS**
> **Description:** See description of home range maps above. These maps depict the home range for each individual elephant per season (wet/dry).
> 
> **Importance:** These maps provide information on the seasonal movement patterns and distributions of elephants, helping us understand how elephant behaviour responds to seasonal changes in the environment and identify potential needs for refining management practices to account for seasonal differences in behaviour.
> 
> **Presentation:** Same presentation as for home range maps above, but one for each season.
> 
> **Protocol:** Maps can be generated in GIS software or R. [Example R code can be found in this code repository](Code/seasonal_mcpMAP.R)
>
**EXCEPTIONAL MOVEMENTS MAPS**
> **Description:** These represent unexpected long-distance movements, but also movements outside of the expected population range, or movements constrained or facilitated by human infrastructure.
> 
> **Importance:**  Alerts management and funders to unique elephant behaviours and circumstances surrounding movement patterns. May also be used to highlight certain irregularities in collar performance.
> 
> **Presentation:**  All GPS fixes from each individual are first converted into lines (i.e., tracks), where each track connects each pair of consecutive GPS fixes and the speed of movement is then calculated between consecutive GPS fixes. For exceptional long-distance movements, a map highlighting the speed of movement is generally useful, as it helps visualise streaking behaviour whenever it occurs. Here, tracks are coloured along a gradient representing low to high speeds. For movements around human infrastructure, it is advised to overlay elephant tracks with either satellite images or detailed maps showing the location and extent of the said infrastructure.
> 
> **Protocol:** Exceptional movements can be identified and maps generated in GIS software or R. Identifying these movements differs depending on the type of movement and context of the study area, so we do not provide specific code.
>
**MAP OF NIGHT AND DAY TRACKS**
> **Description:** The map contains tracks from each individual elephant collar active during the period of interest, where tracks are colored by whether they occurred at night or during the day. Example is provided in Figure x.
> 
> **Importance:** This map provides fine-scaled information for individual elephants, some of which may be of particular conservation concern. It can help identify where animals are moving during the cover of darkness - which can identify areas important for HEC. In places where animals are moving more at night, this can indicate stress potentially due to human activity such as poaching or conflict.
> 
> **Presentation:** All GPS fixes from each individual are converted into lines (i.e., tracks), where each track connects each pair of consecutive GPS fixes. Night and day tracks should be in a different colour for easy individual identification. We recommend using 6 pm to 6 am as night.
> 
> **Protocol:** Maps can be generated in GIS software or R. [Example R code can be found in this code repository](Code/day-night_tracksMAP.R)
>
**COLLAR PERFORMANCE TABLES**
> **Description:** This table provides a summary of all collars active in the period of interest, detailing the days active, the collar model, the reporting schedule, the VHF status (active/inactive), the battery voltage levels, and the priority for the individual elephant to be re-collared.
> 
> **Importance:** Having this information allows for the comparison of different collar makes and settings. Knowing more about collar performance over time can help save/better use funding for collaring exercises and also help to refine settings for collar feedback.
> 
> **Presentation:** Will provide an example.
>
**MAPBOOK FOR EACH INDIVIDUAL**
> **Description:** A full MapBook is expected in a Final Project Report. The MapBook, as developed by Save the Elephants, is a visual summary of individual elephant movements, aimed at providing a concise but comprehensive overview of movements and ranging behaviour. The MapBook typically consists of four panels per individual elephant, with maps detailing overall tracks, home range (estimated by Kernel Density and Minimum Convex Polygon), speed map (along tracks), speed raster (pixels overlayed on tracks and colour-graded by speed), day/night tracks, seasonal tracks/home ranges (tracks colour-graded by season, or seasonal home ranges).
> 
> **Importance:** Provides a full picture of all available data for each individual elephant across the entire duration of the project.
> 
> **Protocol:** Mapbooks can be generated in GIS software or R. [Example R code can be found in this code repository](Code/Mapbook_combining_MAPs.R)

