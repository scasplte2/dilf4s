import shared from "../../lang/ts/eslint.config.js";

// no file of the server's is sanctioned to catch: it calls JSON.parse through core's attempt, the one catch
export default [...shared];
