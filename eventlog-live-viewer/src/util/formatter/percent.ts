import { format, Formatter } from "../formatter";

const percentFormatter: Formatter = (value) => {
  if (value === null) {
    return "--";
  } else {
    return `${format(value, 3)}%`;
  }
};

export default percentFormatter;
