export type Handlers<T> = {
  readonly [K in keyof T as K extends string ? `on${Capitalize<K>}` : never]:
    (payload: T[K]) => string
}

export type ParcelEvents = {
  dispatched: { reference: TrackingCode, destination: string }
  delivered: { reference: TrackingCode, signedBy: string }
}

export type TrackingCode = `PKG-${number}`
