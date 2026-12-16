# httptest2: map live IEM URLs to the shortened fixture paths (see redact.R)
function(request) {
  httptest2::gsub_request(
    request, "https://mesonet.agron.iastate.edu/cgi-bin/request/", "https://iem/")
}
