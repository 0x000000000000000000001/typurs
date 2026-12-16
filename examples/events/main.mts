import type { Handlers, ParcelEvents, TrackingCode } from "./handlers.mjs"

const id: TrackingCode = "PKG-42"
export const messages: Handlers<ParcelEvents> = {
  onDispatched: parcel => parcel.reference + " → " + parcel.destination,
  onDelivered: parcel => parcel.reference + " signed by " + parcel.signedBy
}

export const timeline = [
  messages.onDispatched({ reference: id, destination: "Lyon" }),
  messages.onDelivered({ reference: id, signedBy: "Camille" })
]
