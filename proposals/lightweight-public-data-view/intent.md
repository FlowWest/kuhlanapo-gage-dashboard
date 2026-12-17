# Intent: KuhlaʼNapo lightweight public data view and pipeline cleanup
Authors: Sadie Gill and Skyler Lewis, FlowWest. Status: accepted.

## Problem
The Lake County Land Trust's KuhlaʼNapo restoration page shows monitoring data in three iframes: two plot views from FlowWest's Shiny app (default views set by URL parameters) and a map from a separately hosted TypeScript/Leaflet app. The Shiny app's cold start delays the plots by roughly 10 to 20 seconds (estimated, not timed). The plots offer more detail and options than the audience needs, and because the map is separate, visitors can't easily tell which line belongs to which location. Behind the scenes, the data pipeline that feeds the Shiny app is inelegant and potentially overcomplicated.

## Proposed outcome
Community members and donors get a quick sense of how water on the preserve is behaving, without waiting. One fast-loading view shows monitoring locations, streamgage depth (a stand-in for flow, which isn't measured), groundwater elevation, and lake level over time. The map and plots are linked so each line is easy to match to its location; the exact interaction (such as click or hover highlighting) is for the spec. Visitors come away understanding:

- **Streamgages:** Manning Creek flow is intermittent and differs between the gage above the bifurcation and the two branches below it, a configuration essential to understanding the restoration design.
- **Piezometers:** how much groundwater rises and falls over a year, and where it closely tracks lake level and where it doesn't, especially in the wetland restoration areas.

Behind both the new view and the Shiny app, the data pipeline is cleaned up overall, with improvements carried into rhydrovu where they apply across projects.

## Affected users and systems
- Page visitors, mainly community members and donors
- Lake County Land Trust, owner of the page
- FlowWest's KuhlaʼNapo gage dashboard Shiny app, which remains the detailed public data view
- The TypeScript/Leaflet map app now embedded on the page
- rhydrovu, the shared HydroVu pipeline code, also used by butte-creek-gage-dashboard and whychusModel

## Constraints
- The page is on Wix; one embed replaces the current three.
- The Shiny app's front end stays as it is; its data pipeline can change.
- One shared data pipeline: no second copy of the data cleaning logic.
- Daily data updates are enough.
- Changes to rhydrovu are in scope; any that aren't backwards compatible require evaluating butte-creek-gage-dashboard and whychusModel.
- The data includes months of zero streamflow in the dry season, and real piezometer gaps when data hasn't been downloaded yet or a well is dry.
- Symbology, terminology, and standards match the project's reports and the Shiny app.
- Out of scope: plot options beyond each plot's default view, and variables the plots don't use. Out of scope for now: the groundwater contour map and transect cross-section figures.

## Open questions
- FlowWest approves backend changes and shares significant front-end changes with the Land Trust. Does the Land Trust need to formally sign off before go-live?
- Is there a date this needs to be live by?

## Notes for the spec
- Hosting: consider a static site on free hosting, rebuilt daily by CI/CD. Wix can embed an iframe (HTTPS only, not responsive) or a self-hosted custom element (needs a Premium plan, a connected domain, and no ads).
- Code placement: decide what belongs in rhydrovu (cross-project), in KuhlaʼNapo code shared by both apps (such as data cleaning), or in one app only.
- Display: choose a default time window that stays informative year-round (narrow and recent in the wet season; much longer in the dry season or when recent piezometer data hasn't arrived). Carry over the standard piezometer colors and show elevations in feet Rumsey, the local datum, as well. Consider plain-language captions for the takeaways.
