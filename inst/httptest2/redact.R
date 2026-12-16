# httptest2: shorten recorded IEM fixture paths (tarballs allow 100-byte paths)
function(response) {
  httptest2::gsub_response(
    response, "https://mesonet.agron.iastate.edu/cgi-bin/request/", "https://iem/")
}
