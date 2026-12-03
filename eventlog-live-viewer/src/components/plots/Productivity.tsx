import Plot, { Props } from "@/components/plots/Plot";
import * as z from "@/util/z";

/* Productivity */

const productivityAttrs = z.strictObject({
  name: z.literal("productivity"),
  capNo: z.number(),
});

type ProductivityAttrs = z.infer<typeof productivityAttrs>;

export interface ProductivityProps {
  options?: Partial<Props<ProductivityAttrs>["options"]>;
}

export const ProductivityPlot = (props: ProductivityProps) => (
  <Plot
    name="productivity"
    validateAttrs={(attrs) => z.validate(productivityAttrs, attrs)}
    getSeriesLabel={(attrs) => `Productivity (cap ${attrs.capNo})`}
    getSeriesOptions={(label) => ({ label, spanGaps: true })}
    unit="%"
    options={{
      title: "Productivity",
      width: 600,
      height: 400,
      ...(props.options ?? {}),
    }}
  />
);
