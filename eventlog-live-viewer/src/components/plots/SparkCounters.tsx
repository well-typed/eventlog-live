import Plot, { Props } from "@/components/plots/Plot";
import * as z from "@/util/z";

/* Sparks Created */

const sparksCreatedAttrs = z.strictObject({
  name: z.literal("sparksCreated"),
  capNo: z.number(),
});

type SparksCreatedAttrs = z.infer<typeof sparksCreatedAttrs>;

export interface SparksCreatedProps {
  options?: Partial<Props<SparksCreatedAttrs>["options"]>;
}

export const SparksCreatedPlot = (props: SparksCreatedProps) => (
  <Plot
    name="sparksCreated"
    validateAttrs={(attrs) => z.validate(sparksCreatedAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Created (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Created",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks Dud */

const sparksDudAttrs = z.strictObject({
  name: z.literal("sparksDud"),
  capNo: z.number(),
});

type SparksDudAttrs = z.infer<typeof sparksDudAttrs>;

export interface SparksDudProps {
  options?: Partial<Props<SparksDudAttrs>["options"]>;
}

export const SparksDudPlot = (props: SparksDudProps) => (
  <Plot
    name="sparksDud"
    validateAttrs={(attrs) => z.validate(sparksDudAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Dud (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Dud",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks Overflowed */

const sparksOverflowedAttrs = z.strictObject({
  name: z.literal("sparksOverflowed"),
  capNo: z.number(),
});

type SparksOverflowedAttrs = z.infer<typeof sparksOverflowedAttrs>;

export interface SparksOverflowedProps {
  options?: Partial<Props<SparksOverflowedAttrs>["options"]>;
}

export const SparksOverflowedPlot = (props: SparksOverflowedProps) => (
  <Plot
    name="sparksOverflowed"
    validateAttrs={(attrs) => z.validate(sparksOverflowedAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Overflowed (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Overflowed",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks Converted */

const sparksConvertedAttrs = z.strictObject({
  name: z.literal("sparksConverted"),
  capNo: z.number(),
});

type SparksConvertedAttrs = z.infer<typeof sparksConvertedAttrs>;

export interface SparksConvertedProps {
  options?: Partial<Props<SparksConvertedAttrs>["options"]>;
}

export const SparksConvertedPlot = (props: SparksConvertedProps) => (
  <Plot
    name="sparksConverted"
    validateAttrs={(attrs) => z.validate(sparksConvertedAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Converted (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Converted",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks Fizzled */

const sparksFizzledAttrs = z.strictObject({
  name: z.literal("sparksFizzled"),
  capNo: z.number(),
});

type SparksFizzledAttrs = z.infer<typeof sparksFizzledAttrs>;

export interface SparksFizzledProps {
  options?: Partial<Props<SparksFizzledAttrs>["options"]>;
}

export const SparksFizzledPlot = (props: SparksFizzledProps) => (
  <Plot
    name="sparksFizzled"
    validateAttrs={(attrs) => z.validate(sparksFizzledAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Fizzled (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Fizzled",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks GarbageCollected */

const sparksGarbageCollectedAttrs = z.strictObject({
  name: z.literal("sparksGarbageCollected"),
  capNo: z.number(),
});

type SparksGarbageCollectedAttrs = z.infer<typeof sparksGarbageCollectedAttrs>;

export interface SparksGarbageCollectedProps {
  options?: Partial<Props<SparksGarbageCollectedAttrs>["options"]>;
}

export const SparksGarbageCollectedPlot = (
  props: SparksGarbageCollectedProps,
) => (
  <Plot
    name="sparksGarbageCollected"
    validateAttrs={(attrs) => z.validate(sparksGarbageCollectedAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks GarbageCollected (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Garbage Collected",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);

/* Sparks Remaining */

const sparksRemainingAttrs = z.strictObject({
  name: z.literal("sparksRemaining"),
  capNo: z.number(),
});

type SparksRemainingAttrs = z.infer<typeof sparksRemainingAttrs>;

export interface SparksRemainingProps {
  options?: Partial<Props<SparksRemainingAttrs>["options"]>;
}

export const SparksRemainingPlot = (props: SparksRemainingProps) => (
  <Plot
    name="sparksRemaining"
    validateAttrs={(attrs) => z.validate(sparksRemainingAttrs, attrs)}
    getSeriesLabel={(attrs) => `Sparks Remaining (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit={{ unit: "✨" }}
    options={{
      title: "Sparks Remaining",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);
