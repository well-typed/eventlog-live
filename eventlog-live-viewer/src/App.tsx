import WebSocketProvider from "@/components/WebSocketProvider";
import ExportRequestProvider from "@/components/ExportRequestProvider";
import RefreshProvider from "@/components/refresh/RefreshProvider";
import RefreshSwitch from "@/components/refresh/RefreshSwitch";
import Grid from "@mui/material/Grid";
import Container from "@mui/material/Container";
import ConnectionStatus from "@/components/ConnectionStatus";
import AppBar from "@mui/material/AppBar";
import Toolbar from "@mui/material/Toolbar";
import Box from "@mui/material/Box";
import { HeapProfSamplePlot } from "@/components/plots/HeapProfSample";
import { HeapSizePlot } from "@/components/plots/HeapSize";
import * as GcStats from "@/components/plots/GcStats";
import * as SparkCounters from "@/components/plots/SparkCounters";
import EventlogLiveIcon from "@/components/EventlogLiveIcon";
import Typography from "@mui/material/Typography";
import resolveWebSocketUrl from "@/util/resolveWebSocketUrl";
import uPlot from "uplot";
import "uplot/dist/uPlot.min.css";
import "@/style/uPlot.css";
import CursorSyncProvider from "./components/cursorSync/CursorSyncProvider";
import CursorSyncSwitch from "./components/cursorSync/CursorSyncSwitch";
import ServiceTabs from "./components/ServiceTabs";
import { styled } from "@mui/material/styles";
import { ProductivityPlot } from "./components/plots/Productivity";
import Divider from "@mui/material/Divider";
import Accordion from "@mui/material/Accordion";
import { AccordionDetails, AccordionSummary } from "@mui/material";
import ArrowDropDown from "@mui/icons-material/ArrowDropDown";
import { useId } from "react";

const sizeOfHeapProfSamplePlot = (
  lg: boolean,
  xl: boolean,
): [number, number] => (xl ? [1200, 800] : lg ? [900, 600] : [600, 400]);

export const Offset = styled("div")(({ theme }) => theme.mixins.toolbar);

function ServiceDashboard(): React.JSX.Element {
  // Right-Stacked Legend:
  const hooks: uPlot["hooks"] = {
    init: [
      (self: uPlot) => {
        self.root.classList.add("u-stacked-legend");
      },
    ],
  };
  // Service ID:
  const id = useId();
  return (
    <>
      {/* Heap */}
      <Accordion defaultExpanded>
        <AccordionSummary
          expandIcon={<ArrowDropDown />}
          aria-controls="panel-heap-content"
          id="panel-heap-header"
        >
          <Typography variant="h4">Heap</Typography>
        </AccordionSummary>
        <AccordionDetails>
          <Grid
            container
            spacing={0}
            columns={{ xs: 1, md: 2 }}
            sx={{ justifyContent: "center", alignItems: "start" }}
          >
            {/* Heap Profile */}
            <Grid size={1}>
              <HeapProfSamplePlot
                size={sizeOfHeapProfSamplePlot}
                options={{ hooks }}
              />
            </Grid>

            <Grid
              size={1}
              container
              spacing={0}
              columns={{ xs: 1, xl: 2 }}
              sx={{ justifyContent: "center", alignItems: "start" }}
            >
              {/* Heap Size */}
              <Grid size={1}>
                <HeapSizePlot options={{ hooks }} />
              </Grid>
              {/* GC Stats */}
              <Grid size={1}>
                <GcStats.GcCopiedPlot options={{ hooks }} />
              </Grid>
              <Grid size={1}>
                <GcStats.GcSlopPlot options={{ hooks }} />
              </Grid>
              <Grid size={1}>
                <GcStats.GcFragmentationPlot options={{ hooks }} />
              </Grid>
            </Grid>
          </Grid>
        </AccordionDetails>
      </Accordion>

      {/* Parallelism */}
      <Accordion>
        <AccordionSummary
          expandIcon={<ArrowDropDown />}
          aria-controls={`${id}-panel-parallelism-content`}
          id={`${id}-panel-parallelism-header`}
        >
          <Typography variant="h4">Parallelism</Typography>
        </AccordionSummary>
        <AccordionDetails>
          <Grid
            container
            spacing={0}
            columns={{ xs: 1, md: 2, lg: 3, xl: 4 }}
            sx={{ justifyContent: "start", alignItems: "start" }}
          >
            <Grid size={1}>
              <ProductivityPlot options={{ hooks }} />
            </Grid>
          </Grid>
        </AccordionDetails>
      </Accordion>

      {/* Sparks */}
      <Accordion>
        <AccordionSummary
          expandIcon={<ArrowDropDown />}
          aria-controls={`${id}-panel-sparks-content`}
          id={`${id}-panel-sparks-header`}
        >
          <Typography variant="h4">Sparks</Typography>
        </AccordionSummary>
        <AccordionDetails>
          <Grid
            container
            spacing={0}
            columns={{ xs: 1, md: 2, lg: 3, xl: 4 }}
            sx={{ justifyContent: "start", alignItems: "start" }}
          >
            <Grid size={1}>
              <SparkCounters.SparksCreatedPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksDudPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksOverflowedPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksConvertedPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksFizzledPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksGarbageCollectedPlot options={{ hooks }} />
            </Grid>
            <Grid size={1}>
              <SparkCounters.SparksRemainingPlot options={{ hooks }} />
            </Grid>
          </Grid>
        </AccordionDetails>
      </Accordion>
    </>
  );
}

export default function App(): React.JSX.Element {
  return (
    <WebSocketProvider url={resolveWebSocketUrl()}>
      <ExportRequestProvider>
        <RefreshProvider>
          <CursorSyncProvider>
            <Container maxWidth="xl">
              <AppBar color="default" position="fixed">
                <Toolbar variant="dense">
                  <EventlogLiveIcon
                    sx={[
                      {
                        fontSize: "2.35em",
                        marginRight: 1,
                        marginBottom: "0.22em",
                      },
                    ]}
                  />
                  <Typography
                    variant="h4"
                    sx={{ display: { xs: "none", sm: "inherit" } }}
                  >
                    Eventlog&nbsp;Live
                  </Typography>
                  <Box sx={{ flexGrow: 1 }} />
                  <CursorSyncSwitch />
                  <RefreshSwitch />
                  <ConnectionStatus />
                </Toolbar>
              </AppBar>
              <Offset />
              <ServiceTabs>
                <ServiceDashboard />
              </ServiceTabs>
            </Container>
          </CursorSyncProvider>
        </RefreshProvider>
      </ExportRequestProvider>
    </WebSocketProvider>
  );
}
