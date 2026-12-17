const options = { default: 42 };
export default { options };
type Valid = typeof options.default;
type Invalid = typeof default.options;
export { default as copy };
