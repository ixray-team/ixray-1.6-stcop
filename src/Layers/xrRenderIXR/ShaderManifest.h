/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#pragma once

// The shader stages the game has made, kept between runs: the next start makes them all behind the start screen,
// so a level finds its shaders made
class ShaderManifest : public pureAppStart
{
public:
	void Remember(char Stage, const char* Name, const ShaderExternalMap& Defines);
	void Save();
	virtual void OnAppStart() override;

	struct Record
	{
		char Stage;
		xr_string Name;
		ShaderExternalMap Defines;
	};

	xr_vector<Record> GetLearned();
	// What was learned, and what the shipped list names ($game_shaders$\stages.txt)
	xr_vector<Record> GetStages();
	void WriteList(const xr_vector<Record>& Stages) const;

private:
	void Load();
	bool Add(Record&& Item);

	xrCriticalSection Guard;
	xr_vector<Record> Records;
	xr_hash_set<xr_string> Keys;
	bool IsLoaded = false;
	bool IsChanged = false;
};
