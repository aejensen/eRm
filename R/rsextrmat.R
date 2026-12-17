"rsextrmat" <-
function(RSobj, mat.no = 1)
{
    obj <- rsextrobj(RSobj, start = mat.no, end = mat.no)
    rstats(obj, identity)[[1L]]
}
