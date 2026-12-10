# SPDX-License-Identifier: GPL-3.0-or-later
# xspe_cpm_file(JSON KEY OUT CONSEQUENCE): the file the entry KEY of cpmfile.json pins (JSON: that file's text), in
# the package cache at <cache>/<package lower case>/<version>/<the url's file name>, fetched where it is missing and
# checked against the entry's SHA-512 -> its path in OUT; or "" in OUT after a warning that names the entry, why it
# could not be had (the download's status, or the SHA-512 it has) and CONSEQUENCE. For the files a build can go
# without, as the fonts an HLE serves in place of a console's own (cmake/ctr.cmake, cmake/ps1.cmake, cmake/ps3.cmake),
# which the machine refuses by name when they are missing (or gives a size of 0 in pl:u). The cache: CPM_SOURCE_CACHE, else its environment
# variable, else <source>/.cache/cpm.
include_guard(GLOBAL)

function(xspe_cpm_file json key out consequence)
    string(JSON url GET "${json}" ${key} url)
    string(JSON version GET "${json}" ${key} version)
    string(JSON package GET "${json}" ${key} package)
    string(JSON hash GET "${json}" ${key} hash)
    string(TOLOWER "${package}" package)
    if(CPM_SOURCE_CACHE)
        set(cache "${CPM_SOURCE_CACHE}")
    elseif(DEFINED ENV{CPM_SOURCE_CACHE})
        set(cache "$ENV{CPM_SOURCE_CACHE}")
    else()
        set(cache "${PROJECT_SOURCE_DIR}/.cache/cpm")
    endif()
    get_filename_component(name "${url}" NAME)
    set(path "${cache}/${package}/${version}/${name}")
    set(got "")
    if(EXISTS "${path}")
        file(SHA512 "${path}" got)
        if(NOT got STREQUAL hash)
            file(REMOVE "${path}")
        endif()
    endif()
    if(NOT got STREQUAL hash)
        # no EXPECTED_HASH: with it a download that fails stops the configure ("cannot compute hash on failed
        # download") instead of giving its status
        file(DOWNLOAD "${url}" "${path}.part" STATUS status)
        list(GET status 0 code)
        set(why "")
        if(NOT code EQUAL 0)
            set(why "${status}")
        else()
            file(SHA512 "${path}.part" got)
            if(got STREQUAL hash)
                file(RENAME "${path}.part" "${path}")
            else()
                set(why "its SHA-512 is ${got}, not the ${hash} pinned")
            endif()
        endif()
        if(why)
            file(REMOVE "${path}.part")
            message(WARNING "cpmfile.json's ${key} (${url}) could not be had (${why}): ${consequence}")
            set(path "")
        endif()
    endif()
    set(${out} "${path}" PARENT_SCOPE)
endfunction()
