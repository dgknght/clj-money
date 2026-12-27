// cljsjs/react-dom's externs leave out flushSync, which reagent.dom.client
// installs as Reagent's flush hook. Without this, advanced compilation
// renames it and every re-render after the first fails (see #493).
ReactDOM.flushSync = function(callback) {};
