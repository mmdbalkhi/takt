switch ReactDOM.querySelector("#root") {
| Some(rootEl) =>
  let root = ReactDOM.Client.createRoot(rootEl)
  ReactDOM.Client.Root.render(root, <App />)
| None => ()
}
