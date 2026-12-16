declare module "unknown-runtime" {
  export interface Settings { debug: boolean }
}
declare module "unknown-runtime" {
  export function init(settings: Settings): void
}
declare module "./absent-augmentation.js" { const flag: boolean }
