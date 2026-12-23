#include "jaspPlot.h"
#include "jaspResults.h"


jaspPlot::~jaspPlot()
{
#ifdef JASP_RESULTS_DEBUG_TRACES
	jaspPrint("Destructor of JASPplot("+_title+") is called! ");
#endif

	finalizedHandler();
}

std::string jaspPlot::dataToString(std::string prefix) const
{
	std::stringstream out;

	out <<
		prefix << "aspectRatio: "	<< _aspectRatio << "\n" <<
		prefix << "dims:        "	<< _width << "X" << _height << "\n" <<
		prefix << "error:       '"	<< _error << "': '" << _errorMessage << "'\n" <<
		prefix << "filePath:    "	<< _filePathPng << "\n" <<
		prefix << "status:      "	<< _status << "\n" ;//<<
		//prefix << "has plot:    "	<< (_plotObjSerialized.size() > 0 ? "yes" : "no") << "\n";

	return out.str();
}

Json::Value jaspPlot::dataEntry(std::string & errorMessage) const
{
	Json::Value data(jaspObject::dataEntry(errorMessage));

	data["title"]				= _title;
	data["convertible"]			= true;
	data["data"]				= _filePathPng;
	data["height"]				= _height;
	data["width"]				= _width;
	data["aspectRatio"]			= _aspectRatio;
	data["status"]				= _error ? "error" : _status;
	data["revision"]			= _revision;
	data["name"]				= getUniqueNestedName();
	data["editOptions"]			= _editOptions;
	data["reasonNotEditable"]	= _editOptions.get("reasonNotEditable", "unknown reason");
	//editStatus is the STATUS of the edit-options computation, shared by both producer
	//paths in jaspGraphs: success means the plot is editable, fatalError/validationError
	//mean it is not (with reasonNotEditable carrying the why). Absent editOptions (a
	//genuinely broken plot) keeps the fatalError default.
	data["editStatus"]			= _editOptions.get("editStatus", "fatalError");
	data["editable"]			= !_editOptions.isNull() && data["editStatus"] == "success";

	data["interactive"]				= _interactive;
	data["interactiveConvertError"]	= _interactiveConvertError;
	data["interactiveJsonData"]		= _interactiveJsonData;

	data["export"]					= _export;

	return data;
}

void jaspPlot::initEnvName()
{
	static int counter = 0;

	_envName = "plot_" + std::to_string(counter++);
}

void jaspPlot::setPlotObject(Rcpp::RObject obj)
{
	Rcpp::List plotInfo = Rcpp::List::create(Rcpp::_["obj"] = obj, Rcpp::_["width"] = _width, Rcpp::_["height"] = _height, Rcpp::_["revision"] = _revision);

	if (!_editing)
		_filePathPng = "";

	jaspResults::setObjectInEnv(_envName, plotInfo);

	if (connectedToJaspResults())
		renderPlot();

}

void jaspPlot::renderPlot()
{
	// if a png exists the plot was already rendered, unless we're editing it
	if (_filePathPng != "" && !_editing)
		return;

	// empty plots were added to the state
	Rcpp::RObject plotInfoObj = jaspResults::getObjectFromEnv(_envName);
	if (plotInfoObj.isNULL())
		return;

	Rcpp::List plotInfo = Rcpp::as<Rcpp::List>(plotInfoObj);
	Rcpp::RObject obj = plotInfo["obj"];

	if(!obj.isNULL())
	{

		jaspPrint("Now rendering a plot with name: " + _name);

		static Rcpp::Function tryToWriteImage = Rcpp::Environment::namespace_env("jaspBase")["tryToWriteImageJaspResults"];
		Rcpp::List writeResult, oldPlotInfo;
		if (_editing)
		{
			oldPlotInfo = Rcpp::List();
			_revision++;
			writeResult = tryToWriteImage(Rcpp::_["width"] = _width, Rcpp::_["height"] = _height, Rcpp::_["plot"] = obj, Rcpp::_["oldPlotInfo"] = oldPlotInfo, Rcpp::_["relativePathpng"] = _filePathPng, Rcpp::_["relativePathJson"] = Rcpp::String(_interactiveJsonData));
		}
		else
		{
			//getOldPlotInfo may update height & width
			oldPlotInfo = getOldPlotInfo(plotInfo);
			writeResult = tryToWriteImage(Rcpp::_["width"] = _width, Rcpp::_["height"] = _height, Rcpp::_["plot"] = obj, Rcpp::_["oldPlotInfo"] = oldPlotInfo, Rcpp::_["relativePathpng"] = R_NilValue);
		}

		// we need to overwrite plot functions with their recordedplot result
		if(Rcpp::is<Rcpp::Function>(obj) && writeResult.containsElementNamed("obj"))
			plotInfo["obj"] = writeResult["obj"];

		if(writeResult.containsElementNamed("png"))
			_filePathPng = Rcpp::as<Rcpp::String>(writeResult["png"]);

		_editOptions = Json::nullValue;

		if(writeResult.containsElementNamed("editOptions") && !Rf_isNull(writeResult["editOptions"]))
		{
			std::string editOptionsStr = Rcpp::as<Rcpp::String>(writeResult["editOptions"]);

			if(editOptionsStr != "")
			{
				_editOptions = Json::objectValue;
				Json::Reader().parse(editOptionsStr, _editOptions);

                // JSONCPP_STRING          err;
                // Json::CharReaderBuilder jsonReaderBuilder;
                // std::unique_ptr<Json::CharReader> const jsonReader(jsonReaderBuilder.newCharReader());

				// jsonReader->parse(editOptionsStr.c_str(), editOptionsStr.c_str() + editOptionsStr.length(), &_editOptions, &err);


			}
		}

		if(writeResult.containsElementNamed("interactive"))
		{
			_interactive = Rcpp::as<bool>(writeResult["interactive"]);
			if (_interactive)
			{
				if(writeResult.containsElementNamed("interactiveConvertError"))
				{
					_interactiveConvertError = Rcpp::as<std::string>(writeResult["interactiveConvertError"]);
					_interactiveJsonData = "";
				}
				else if (writeResult.containsElementNamed("interactiveJsonData"))
				{
					std::string interactiveJsonDataStr = Rcpp::as<std::string>(writeResult["interactiveJsonData"]);
					_interactiveJsonData = interactiveJsonDataStr;
					//Json::Reader().parse(interactiveJsonDataStr, _interactiveJsonData);
					_interactiveConvertError = "";
				}
				else
					_interactiveConvertError = "Unknown error converting interactive plot to JSON";
			}
		}


		if(writeResult.containsElementNamed("error"))
		{
			_error			= true;
			_errorMessage	= Rcpp::as<Rcpp::String>(writeResult["error"]);
		}
		else
		{
			_error = false;
			_errorMessage.clear();
		}

		complete();

		jaspResults::setObjectInEnv(_envName, plotInfo);
	}
}

Rcpp::RObject jaspPlot::getPlotObject() const
{
	Rcpp::RObject plotInfo = jaspResults::getObjectFromEnv(_envName);
	if (!plotInfo.isNULL() && Rcpp::is<Rcpp::List>(plotInfo))
	{

		Rcpp::List plotInfoList = Rcpp::as<Rcpp::List>(plotInfo);
		if (plotInfoList.containsElementNamed("obj"))
			return Rcpp::as<Rcpp::RObject>(plotInfoList["obj"]);

	}
	return R_NilValue;
}

void jaspPlot::setUserPlotChangesFromRStateObject()
{
	Rcpp::RObject plotInfo = jaspResults::getObjectFromEnv(_envName);
	if (plotInfo.isNULL() || !Rcpp::is<Rcpp::List>(plotInfo))
		return;

	Rcpp::List plotInfoList = Rcpp::as<Rcpp::List>(plotInfo);

	if (plotInfoList.containsElementNamed("width"))
		_width = Rcpp::as<int>(plotInfoList["width"]);

	if (plotInfoList.containsElementNamed("height"))
		_height = Rcpp::as<int>(plotInfoList["height"]);

	if (plotInfoList.containsElementNamed("revision"))
		_revision = Rcpp::as<int>(plotInfoList["revision"]);
}

Rcpp::List jaspPlot::getOldPlotInfo(Rcpp::List & plotInfo)
{
	std::vector<std::string> names;
	getUniqueNestedNameVector(names);
	jaspPlot * oldPlot = dynamic_cast<jaspPlot *>(getOldObjectFromUniqueNestedNameVector(names));

	if (oldPlot == nullptr)
	{
		jaspPrint("could not find an old plot");
		return Rcpp::List();
	}
	jaspPrint("found a " + oldPlot->type() + " with name: " + oldPlot->_name + ". Resized by user: " + (oldPlot->_resizedByUser ? "yes" : "no"));

	if (oldPlot->_resizedByUser)
	{
		_width				= oldPlot->_width;
		_height				= oldPlot->_height;
		plotInfo["width"]	= _width;
		plotInfo["height"]	= _height;
	}

	if (oldPlot->_editOptions == Json::nullValue)
		return Rcpp::List();
	else
		return	Rcpp::List::create(
					Rcpp::_["editOptions"]	= Rcpp::String(oldPlot->_editOptions.toStyledString()),
					Rcpp::_["oldPlot"]		= oldPlot->getPlotObject()
				);

}

Json::Value jaspPlot::convertToJSON() const
{
	Json::Value obj		= jaspObject::convertToJSON();

	obj["aspectRatio"]			= _aspectRatio;
	obj["width"]				= _width;
	obj["height"]				= _height;
	obj["status"]				= _status;
	obj["filePathPng"]			= _filePathPng;
	obj["revision"]				= _revision;
	obj["environmentName"]		= _envName;
	obj["editOptions"]			= _editOptions;
	obj["resizedByUser"]		= _resizedByUser;

	obj["interactive"]				= _interactive;
	obj["interactiveConvertError"]	= _interactiveConvertError;
	obj["interactiveJsonData"]		= _interactiveJsonData;

	obj["export"]					= _export;

	return obj;
}

void jaspPlot::convertFromJSON_SetFields(Json::Value in)
{
	jaspObject::convertFromJSON_SetFields(in);

	_aspectRatio	= in.get("aspectRatio",		0.0f).asDouble();
	_width			= in.get("width",			-1).asInt();
	_height			= in.get("height",			-1).asInt();
	_revision		= in.get("revision", 		0).asInt();
	_status			= in.get("status",			"complete").asString();
	_filePathPng	= in.get("filePathPng",		"null").asString();
	_envName		= in.get("environmentName",	_envName).asString();
	_editOptions	= in.get("editOptions",		Json::nullValue);
	_resizedByUser	= in.get("resizedByUser",	false).asBool();

	_interactive				= in.get("interactive", 				false).asBool();
	_interactiveConvertError	= in.get("interactiveConvertError", 	"").asString();
	_interactiveJsonData		= in.get("interactiveJsonData", 		"").asString();

	_export						= in.get("export",					Json::nullValue);

	setUserPlotChangesFromRStateObject();

	/*JASP_OBJECT_TIMERBEGIN
	std::string jsonPlotObjStr = in.get("plotObjSerialized", "").asString();
	_plotObjSerialized = Rcpp::Vector<RAWSXP>(jsonPlotObjStr.begin(), jsonPlotObjStr.end());
	JASP_OBJECT_TIMEREND(converting from JSON)*/
}

std::string jaspPlot::toHtml() const
{
	std::stringstream out;

	out << "<div class=\"status " << _status << "\">" "\n"
		<< htmlTitle() << "\n";

	if(_error || _errorMessage != "")
	{
		out << "<p class=\"error\">\n";
		if(_error		      ) out << "error: <i>'" << _error << "'</i>";
		if(_errorMessage != "") out << (_error       ? " msg: <i>'" : "errormessage: <i>'") << _errorMessage << "'</i>";
		out << "\n</p>";
	}
	else
		out << "<img src=\"" << _filePathPng << "\" height=\"" << _height << "\" width=\"" << _width << "\" alt=\"a plot called " << _title << "\">";

	out << "</div>\n";

	return out.str();
}

Rcpp::List jaspPlot::toRObject()
{
	// The analysis built the plot with encoded column names: give it decoded, as JASP draws it (see .decodedPlotObject)
	static Rcpp::Function decodedPlotObject = Rcpp::Environment::namespace_env("jaspBase")[".decodedPlotObject"];

	Rcpp::List lst = Rcpp::List::create(Rcpp::Named("plotObject") = decodedPlotObject(getPlotObject()));
	lst.attr("title") = decodeColumnNames(_title);
	lst.attr("class") = Rcpp::CharacterVector({"jaspPlotWrapper", "jaspWrapper"});

	// Include the export field so RoboReport and other RDS consumers can
	// access machine-readable data (e.g., computed effect sizes) that the
	// analysis author tagged onto the plot. Survives RDS stripping.
	if (!_export.isNull())
	{
		static Rcpp::Function fromJSON_export = Rcpp::Environment::namespace_env("jaspBase")["fromJSON"];
		Json::StreamWriterBuilder builder;
		std::string exportJson = Json::writeString(builder, _export);
		lst["export"] = Rcpp::as<Rcpp::List>(fromJSON_export(exportJson));
	}

	// the reason this function is not const
	Rcpp::Environment jaspObjectEnvironment = Rcpp::new_env();
	jaspObjectEnvironment.assign("jaspObject", Rcpp::as<Rcpp::RObject>(Rcpp::wrap(jaspPlot_Interface(this))));
	lst.attr("jaspObjectEnvironment") = jaspObjectEnvironment;

	return lst;
}

// ---- jaspPlot_Interface::setExport / getExport ----
// Defined here (not inline in the header) because the conversions between
// Rcpp::List and Json::Value require non-trivial logic.

void jaspPlot_Interface::setExport(Rcpp::List exportData)
{
	jaspPlot* plot = (jaspPlot*)myJaspObject;
	plot->_export = plot->RObject_to_JsonValue(exportData);
	myJaspObject->notifyParentOfChanges();
}

Rcpp::List jaspPlot_Interface::getExport()
{
	jaspPlot* plot = (jaspPlot*)myJaspObject;
	if (plot->_export.isNull() || plot->_export.empty())
		return Rcpp::List();

	// Convert Json::Value -> string -> R list via jsonlite (jaspBase dep).
	static Rcpp::Function fromJSON_getExport =
		Rcpp::Environment::namespace_env("jaspBase")["fromJSON"];
	Json::StreamWriterBuilder builder;
	std::string jsonStr = Json::writeString(builder, plot->_export);
	return Rcpp::as<Rcpp::List>(fromJSON_getExport(jsonStr));
}
