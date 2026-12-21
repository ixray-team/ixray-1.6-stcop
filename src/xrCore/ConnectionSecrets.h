#pragma once

// Returns connection options or a command line with the passwords and the key hidden, for logging only.
// A value lasts until the next '/', exactly as the option parsers read it.
inline xr_string HideConnectionSecrets(const char* options)
{
	xr_string result = options != nullptr ? options : "";

	for (const char* key : { "psw=", "pass=", "cdkey=" })
	{
		size_t pos = 0;
		while ((pos = result.find(key, pos)) != xr_string::npos)
		{
			pos += xr_strlen(key);
			const size_t end = std::min(result.find('/', pos), result.size());
			result.replace(pos, end - pos, "***");
		}
	}

	return result;
}
