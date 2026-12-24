export interface Point {
  x: number;
  y: number;
}

export type Shape =
  | { tag: "Circle"; value: Point }
  | { tag: "Square"; value: number };

export type Size =
  | { tag: "Small" }
  | { tag: "Large" };

export interface GeometryApi {
  area(s: Shape): number;
  describe(name: string, count: bigint): string;
  sizes(xs: Iterable<number>): Iterable<Size>;
  parse(text: string): bigint;
  find(xs: Iterable<string>, wanted: string): bigint | undefined;
  report(text: string): Promise<void>;
  measure(x: number): Promise<number>;
}

export declare class ForgError extends Error {
  error: unknown;
}

export declare const Geometry: { load(): Promise<GeometryApi> };
