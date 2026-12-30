/* TypeScript file generated from EscapedNames.res by genType. */

/* eslint-disable */
/* tslint:disable */

import * as EscapedNamesJS from './EscapedNames.res.js';

export type variant = "Illegal\"Name" | "café\npath\\name";

export type UppercaseVariant = "Illegal\"Name";

export type polymorphicVariant = "Illegal\"Name" | "line\nbreak" | "A";

export type polymorphicVariantWithPayload = 
    "back\\slash"
  | { NAME: "line\nbreak"; VAL: number }
  | { NAME: "\"q\""; VAL: string };

export type numericVariantWithPayload = 
    1
  | 2
  | { NAME: 3; VAL: number }
  | { NAME: "04"; VAL: string };

export type object_ = {
  readonly normalField: number; 
  readonly "escape\"me": number; 
  readonly "line\nbreak": number; 
  readonly A: number
};

export type record = {
  readonly normalField: variant; 
  readonly "Renamed'Field": number; 
  readonly "Illegal-field name": number; 
  readonly UPPERCASE: number
};

export type props = {};

export const polymorphicVariant: (x:"A" | "line\nbreak") => "A" | "line\nbreak" = EscapedNamesJS.polymorphicVariant as any;

export const polymorphicVariantWithPayload: (x:
    "\"q\""
  | { NAME: "line\nbreak"; VAL: number }) => 
    "\"q\""
  | { NAME: "line\nbreak"; VAL: number } = EscapedNamesJS.polymorphicVariantWithPayload as any;

export const numericVariantWithPayload: (x:
    1
  | 2
  | { NAME: "04"; VAL: string }
  | { NAME: 3; VAL: number }) => 
    1
  | 2
  | { NAME: "04"; VAL: string }
  | { NAME: 3; VAL: number } = EscapedNamesJS.numericVariantWithPayload as any;

export const object_: {
  readonly A: number; 
  readonly "escape\"me": number; 
  readonly "line\nbreak": number
} = EscapedNamesJS.object_ as any;

export const myRecord: record = EscapedNamesJS.myRecord as any;

export const Icon_Add: React.ComponentType<{}> = EscapedNamesJS.Icon_Add as any;

export const SomeValue: string = EscapedNamesJS.SomeValue as any;
