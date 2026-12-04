import { Formatter } from "../formatter";
import siFormatter from "./si";

const byteFormatter: Formatter = siFormatter("", "B");

export default byteFormatter;
