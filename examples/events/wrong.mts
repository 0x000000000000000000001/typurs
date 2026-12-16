import { messages } from "./main.mjs"
import type { TrackingCode } from "./handlers.mjs"
const id: TrackingCode = "WRONG"
messages.onDelivered({ reference: id, destination: "Lyon" })
messages.onReturned({ reference: id })
