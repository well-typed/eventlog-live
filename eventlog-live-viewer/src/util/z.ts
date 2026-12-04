import * as z from "zod/mini";
export * from "zod/mini";

/* Resource */

export type Resource = z.infer<typeof resource>;

export const resource = z.partialRecord(z.string(), z.any());

/* Resource */

export type Service = z.infer<typeof service>;

export namespace Service {
  export type Name = string;
  export type InstanceId = string;

  export const UNKNOWN_SERVICE_NAME = "unknown";

  export function name(service: Service): Service.Name {
    return service["service.name"] ?? UNKNOWN_SERVICE_NAME;
  }

  export const UNKNOWN_SERVICE_INSTANCE_ID = "unknown";

  export function instanceId(service: Service): Service.Name {
    return service["service.instance.id"] ?? UNKNOWN_SERVICE_INSTANCE_ID;
  }
}

export const service = z.looseObject({
  "service.name": z.optional(z.string()),
  "service.instance.id": z.optional(z.string()),
});

/* Instrumentation Scope */

export type InstrumentationScope = z.infer<typeof instrumentationScope>;

export const instrumentationScope = z.strictObject({
  name: z.string(),
  version: z.string(),
});

/* Attributes */

export type Attrs = z.infer<typeof attrs>;

export const attrs = z.partialRecord(z.string(), z.any());

/* Series Attributes */

export type SeriesAttrs = z.infer<typeof seriesAttrs>;

export const seriesAttrs = z.catchall(
  z.strictObject({ name: z.string() }),
  z.any(),
);

/* Series */

export type Series = z.infer<typeof series>;

export const series = z.strictObject({
  attrs: seriesAttrs,
  yValues: z.array(z.nullable(z.number())),
});

/* AlignedData */

export type AlignedData = z.infer<typeof alignedData>;

export const alignedData = z.strictObject({
  xValues: z.array(z.number()),
  series: z.array(series),
});

/* ViewerTelemetry */

export type ViewerTelemetry = z.infer<typeof viewerTelemetry>;

export const viewerTelemetry = z.looseRecord(
  z.literal([
    "heapSize",
    "heapProfSample",
    "gcCopied",
    "gcSlop",
    "gcFragmentation",
    "productivity",
    "sparksCreated",
    "sparksDud",
    "sparksOverflowed",
    "sparksConverted",
    "sparksFizzled",
    "sparksGarbageCollected",
    "sparksRemaining",
  ]),
  z.optional(z.nullable(alignedData)),
);

/* ViewerExportRequest */

export type ViewerExportRequest = z.infer<typeof viewerExportRequest>;

export const viewerExportRequest = z.strictObject({
  resource: resource,
  scope: instrumentationScope,
  telemetry: viewerTelemetry,
});
