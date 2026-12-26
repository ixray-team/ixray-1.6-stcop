# Texture Editor

Open **Game → Editors → Texture Editor**. The tool inspects the active game's `$game_textures$` contents and their `.thm` companions. It works from the main menu as well as in a level and can remain open while a Viewer is switched.

## Controls and data

- **All** lists detected textures, their validation state and file-type counts. The initial scan reports progress while DDS metadata and THM files are inspected in parallel.
- **Search** filters the list. **Show invalid first** changes ordering, while **Show only dds and thm in stats** reduces the file-type report. The validation checkboxes select which findings are treated as invalid and refresh the results.
- Hover a texture for its full path, metadata and preview. Select it to open the detailed view with validation findings, metadata, a larger preview and the available THM parameters.
- **Save - THM**, **View - mipmaps**, and **View - color channels** are placeholders in the current implementation; they do not perform those operations. Do not treat the detailed THM controls as a completed save workflow.
- Preferences are stored in `$app_data_root$/texture_editor_settings.bin`. Texture and THM data are read from the active game's normal content and addon sources, not from a separate viewer copy.

File enumeration takes a locked, owned snapshot of VFS paths. Texture requests are serialized with respect to other texture requests, while metadata work within one scan remains parallel. The current filename shown during scanning is protected by a lock and cannot retain a pointer into a later VFS revision or a previous Viewer. Paths too long for the fixed engine texture path are counted and skipped rather than copied past the buffer.

## Limitations

The tool reads DDS metadata; unsupported or malformed files are reported as invalid rather than becoming valid textures. The THM editing controls are present in the detailed view, but the save action is not implemented. This tool does not create a separate renderer or isolate the global texture cache between the game and Viewer.

## Post-build checks

- Open the tool from the main menu and during a level. Wait for the initial scan to finish, search the list, select a texture and inspect its tooltip and detailed view.
- While a scan is running, close the tool and switch Viewer modes. Reopen it and confirm that the scan completes without a stale-path crash or missing textures.
- Change the validation settings with a texture selected. Confirm that the old selection closes and the refreshed list can be selected again.
- Run `viewer_lifecycle_test menu_only <save>` and an in-game lifecycle test. The tool-window check waits for the real texture scan to complete before closing each Viewer; a rendered window alone is not sufficient. Check the log for the Texture Editor result and the final autotest verdict.
