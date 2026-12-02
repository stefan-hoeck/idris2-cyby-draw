module CyBy.Draw.I18n

import public Web.Async.Extra.I18n
import public CyBy.Draw.Event
import public Web.Async
import Text.Molfile.Types

%default total

public export
interface DOMLocal => ExtraLocal => DrawLocal where
  abbreviations : String
  angle         : String
  atomType      : String
  benzene       : String
  boron         : String
  bromine       : String
  carbon        : String
  centerTxt     : String
  charge        : String
  chlorine      : String
  cyclobutane   : String
  cycloheptane  : String
  cyclohexane   : String
  cyclooctane   : String
  cyclopentane  : String
  cyclopropane  : String
  detailsTxt    : String
  doubleBond    : String
  element       : String
  eraseTxt      : String
  fluorine      : String
  isotope       : String
  length        : String
  loadTxt       : String
  mix           : String
  nitrogen      : String
  oxygen        : String
  phosphorous   : String
  pse           : String
  pseLong       : String
  redoTxt       : String
  saveTxt       : String
  sciFiSym      : SciFiSym -> String
  selectTxt     : String
  setCharge     : String
  setElement    : String
  setMass       : String
  singleBnd     : String
  singleDown    : String
  singleEither  : String
  singleUp      : String
  sulfur        : String
  tripleBond    : String
  undoTxt       : String
  xcoord        : String
  ycoord        : String
  zoomInTxt     : String
  zoomOutTxt    : String

  copied        : JS es ()
  readErr       : String -> JS es ()

  logDrawEvent  : DrawEvent -> JS es ()
  logOpened     : String -> JS es ()
  noMetadata    : String -> JS es ()
  wrongFileType : String -> JS es ()

export %inline
DrawLocal => Loggable JS DrawEvent where logLoggable = logDrawEvent
