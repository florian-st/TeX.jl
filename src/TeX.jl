module TeX
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Dependencies
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
using Printf
using Dates


## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Core Types
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
struct TeX_String <: AbstractString
  content::String
end

## Maybe remove this
mutable struct TeX_Document
  preamble::Vector{String}
  body::Vector{TeX_String}
end


## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Conversions
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
function tex(s::TeX_String)
  return s
end

function tex(s::String)
  escaped = replace(
    s,
    "&" => "\\&",
    "%" => "\\%",
    "\$" => "\\\$",
    "#" => "\\#",
    "_" => "\\_",
    "{" => "\\{",
    "}" => "\\}",
    "\\" => "\\\\",
    "~" => "\\~",
    "^" => "\\^",
    "|" => "\\|",
    "<" => "\\textless",
    ">" => "\\textgreater",
  )

  return TeX_String(escaped)
end

function tex(x::Integer)
  return TeX_String(string(x))
end

function tex(x::Bool)
  return TeX_String(string(x))
end

function tex(x::Number; digits::Int=2)
  return TeX_String(@sprintf("%.*f", digits, x))
end

function tex(x::Missing; d::String="missing")
  return TeX_String(d)
end

function tex(x::Nothing; d::String="nothing")
  return TeX_String(d)
end

function tex(x::Union{Date,DateTime}; format::String="yyyy-mm-dd")
  return TeX_String(Dates.format(x, format))
end

## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Basic Tables
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## NOTE(florian): A table is considered a Vector of rows. A row is a Vector of cells. Each cell spans a particular range in the grid of the table, on which the column alignments are created. Table Cells are purely structural, no content formatting should ever have to happen at this point.  (06.01.2025, 00:07)
## NOTE(florian): I think I will even skip the row part. A table is a stream of cells, with periodic row breaks. (06.01.2025, 00:33)
## NOTE(florian): I think Cells should keep track of their row, to insert rules. Rules can only be in the first cell of each row. (06.01.2025, 10:46)
mutable struct TeX_Cell
  content::TeX_String
  delimiter::String
  row::Int
  span::Int
end

function Base.hash(cell::TeX_Cell, h::UInt)
  hash(cell.content, h)
end

function Base.isequal(a::TeX_Cell, b::TeX_Cell)
  isequal(a.content, b.content)
end

function Base.:(==)(a::TeX_Cell, b::TeX_Cell)
  a.content == b.content
end

mutable struct TeX_Rule
  content::String
  row::Int
end

mutable struct TeX_Tabular
  aligns::Vector{String}
  cells::Vector{TeX_Cell}
  rules::Vector{TeX_Rule}
  align::String
end

function tex(tbl::TeX_Tabular)
  io = IOBuffer()

  write(io, "\\begin{tabular}", "[", tbl.align, "]", "{", join(tbl.aligns), "}\n")
  write(io, cells_rules_write(tbl.cells, tbl.rules))
  write(io, "\\end{tabular}")

  return TeX_String(String(take!(io)))
end

mutable struct TeX_Longtable
  aligns::Vector{String}
  cells::Vector{TeX_Cell}
  rules::Vector{TeX_Rule}
end

function tex(tbl::TeX_Longtable)
  io = IOBuffer()

  write(io, "\\begin{longtable}", "{", join(tbl.aligns), "}\n")
  write(io, cells_rules_write(tbl.cells, tbl.rules))
  write(io, "\\end{longtable}")

  return TeX_String(String(take!(io)))
end

function cells_rules_write(cells::Vector{TeX_Cell}, rules::Vector{TeX_Rule})
  io = IOBuffer()

  ## Construct by row:
  cell_rows_all = getproperty.(cells, :row)
  rules_rows_all = getproperty.(rules, :row)
  rows_unique = sort(unique(vcat(cell_rows_all, rules_rows_all)))

  for (i, r) in enumerate(rows_unique)
    cells_relevant = cells[cell_rows_all.==r]
    rules_relevant = rules[rules_rows_all.==r]

    ## Cases on how to write the first cell:
    row_has_no_rules = isempty(rules_relevant)
    row_has_no_cells = isempty(cells_relevant)

    if row_has_no_rules
      for c in cells_relevant
        write(io, string(c.content.content, c.delimiter))
      end
      continue
    end

    if row_has_no_cells
      write(io, join(getproperty.(rules_relevant, :content), " "))
      continue
    end

    if !row_has_no_rules && !row_has_no_cells
      cell_first = cells_relevant[1]
      other_cells = cells_relevant[2:end]

      ## First cell:
      write(
        io,
        join(
          vcat(
            getproperty.(rules_relevant, :content),
            cell_first.content.content,
            cell_first.delimiter,
          ),
          " ",
        ),
      )

      ## Other cells:
      for c in other_cells
        write(io, string(c.content.content, c.delimiter))
      end
    end

    if row_has_no_rules && row_has_no_cells
      error("There should be no row with neither rules nor cells")
    end
  end

  return String(take!(io))
end

function longtable_header_cells_create(col_headers::Vector{String})
  row_header = string(join(col_headers, " & "), "\\\\\n")
  n = length(col_headers)

  content = string(
    "\\toprule\n",
    row_header,
    "\\midrule\n",
    "\\endfirsthead\n",
    "\\multicolumn{$(n)}{@{}l}{\\ldots\\ \\small continued}\\\\\n",
    "\\midrule\n",
    row_header,
    "\\midrule\n",
    "\\endhead\n",
    "\\midrule\n",
    "\\multicolumn{$(n)}{r@{}}{\\small continued\\ldots}\\\\\n",
    "\\endfoot\n",
    "\\bottomrule\n",
    "\\endlastfoot\n",
  )

  return TeX_Cell(TeX_String(content), "\n", 1, 1)
end

function longtable_header_cells_create(col_headers::Vector{TeX_String})
  longtable_header_cells_create(getproperty.(col_headers, :content))
end

function aligns_determine(cols::AbstractVector, si_digits::Int)

  aligns = fill("l", length(cols))
  for (i, col) in enumerate(cols)
    idx_nomiss = .!ismissing.(col)
    if any(idx_nomiss)
      t = nonmissingtype(eltype(col))

      if t <: Int
        col_relev = col[idx_nomiss.*isfinite.(col)]
        n_digits = maximum(length.(digits.(col_relev)))
        aligns[i] = string("S[", "table-format=$(n_digits).0", "]")
      end

      if t <: AbstractFloat
        col_relev = col[map(x -> !ismissing(x) && isfinite(x), col)]
        n_digits = maximum(length.(digits.(floor.(Int64, col_relev))))
        aligns[i] = string(
          "S[",
          "table-format=$(n_digits).$(si_digits),",
          "round-mode=places,",
          "round-precision=$(si_digits)",
          "]",
        )
      end
    end
  end

  return aligns
end

## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Compiling
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
function tex_compile(
  path::String,
  doc::TeX_Document,
  engine::String="latexmk",
  engine_flags::Vector{String}=String["-pdflua"],
  n_runs::Int=1,
)
  tex_compile(path, string(doc), engine, engine_flags, n_runs)
end

function tex_compile(
  path::String,
  doc::String,
  engine::String="lualatex",
  engine_flags::Vector{String}=String["-pdf"],
  n_runs::Int=1,
)
  ## File names:
  name_pdf = last(splitpath(path))
  name_base = first(splitext(name_pdf))
  name_tex = string(name_base, ".tex")
  name_log = string(name_base, ".log")

  ## File paths:
  dir_orig = pwd()
  dir_tmp = mktempdir()
  path_tmp_tex = joinpath(dir_tmp, name_tex)
  path_tmp_pdf = joinpath(dir_tmp, name_pdf)
  path_tmp_log = joinpath(dir_tmp, name_log)

  ## Create temporary tex file:
  open(path_tmp_tex, "w") do io
    write(io, doc)
  end

  ## Compile the temporary tex file:
  cd(dir_tmp)

  ## TODO: Error handling... (03.12.2025, 21:08)
  out = nothing
  err = nothing
  code = nothing
  for run in 1:n_runs
    Base.run(Cmd(vcat(String[engine], engine_flags, String[name_tex])))
    mv(path_tmp_pdf, path; force=true)
  end

  cd(dir_orig)
  rm(dir_tmp; force=true, recursive=true)

  return nothing
end


## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Extension: Model Tables
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
@kwdef mutable struct Model_Column
  headers::Vector{TeX_String}
  labels::Vector{TeX_String}
  values_main::Vector{TeX_String}
  values_below::Vector{TeX_String}
  values_beside::Vector{TeX_String}
  ## Stuff below column:
  stats::Vector{Pair{TeX_String,TeX_String}}
end

function table_model_create(columns::Vector{Model_Column}; show_below::Bool=true)

  ## Input checks:
  ## ...
  ## ...
  ## ...

  n_cols = length(columns) + 1
  labels_all = unique(reduce(vcat, getproperty.(columns, :labels)))
  header_longest = maximum(length.(getproperty.(columns, :headers)))
  belows_all = stats_collect(columns)

  cells = TeX_Cell[]
  rules = TeX_Rule[]

  ## Construct header:
  push!(rules, TeX_Rule("\\toprule", header_longest * (-2)))
  for r in 1:header_longest
    push!(cells, TeX_Cell(TeX_String(""), " & ", r * -1, 1))
    for (j, col) in enumerate(columns)

      delim = (j != (n_cols - 1)) ? " & " : "\\\\\n"
      content = (length(col.headers) >= r) ? reverse(col.headers)[r] : TeX_String("")

      push!(cells, TeX_Cell(content, delim, r * -1, 1))
    end
  end

  ## Construct data:
  r = 1
  push!(rules, TeX_Rule("\\midrule", r))
  for (i, l) in enumerate(labels_all)
    push!(cells, TeX_Cell(l, " & ", r, 1))

    if show_below
      push!(cells, TeX_Cell(TeX_String(""), " & ", r + 1, 1))
    end

    ## Build main row:
    for (j, col) in enumerate(columns)
      delim = (j != (n_cols - 1)) ? " & " : "\\\\\n"
      idx_label = findfirst(col.labels .== l)

      content_main = if !isnothing(idx_label)
        TeX_String(
          string(col.values_main[idx_label].content, col.values_beside[idx_label].content),
        )
      else
        TeX_String("")
      end

      push!(cells, TeX_Cell(content_main, delim, r, 1))

      if show_below
        content_below = !isnothing(idx_label) ? col.values_below[idx_label] : TeX_String("")
        push!(cells, TeX_Cell(content_below, delim, r + 1, 1))
      end
    end
    show_below ? (r += 2) : (r += 1)
  end

  ## Below part:
  if !isempty(belows_all)
    push!(rules, TeX_Rule("\\midrule", r))

    for (i, l) in enumerate(belows_all)
      push!(cells, TeX_Cell(l, " & ", r, 1))
      for (j, col) in enumerate(columns)
        delim = (j != (n_cols - 1)) ? " & " : "\\\\\n"
        idx_label = findfirst(first.(col.stats) .== l)
        content_below = !isnothing(idx_label) ? last(col.stats[idx_label]) : TeX_String("")

        push!(cells, TeX_Cell(content_below, delim, r, 1))
      end
      r += 1
    end
  end
  push!(rules, TeX_Rule("\\bottomrule", r))


  ## Finish up:
  tbl = TeX_Tabular(fill("r", n_cols), cells, rules, "t")

  return tbl
end

function stats_collect(columns)
  s = TeX_String[]

  for column in columns
    for stat in column.stats
      l = first(stat)
      if l ∉ s
        push!(s, l)
      end
    end
  end

  return s
end


## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Extensions: Stats Table
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
@kwdef mutable struct Statistics_Column{T}
  id::String
  label::Vector{TeX_String}
  ## NOTE: Each function takes the complete vector of data and returns a Vector of TeX_String.
  print::Function
  total::Function
  alignment::Function
  ##
  content::Vector{T}
end

function stat_set!(x::Vector{Statistics_Column}, idx::Int64, id::String, value::Any)
  idx_stat = findfirst(getproperty.(x, :id) .== id)
  stat_rel = x[idx_stat]

  stat_rel.content[idx] = value

  return nothing
end

function stat_sort!(data::Vector{Statistics_Column}, id::String, reverse::Bool)
  col = findfirst(getproperty.(data, :id) .== id)
  idx = sortperm(data[col].content; rev=reverse)

  for c in data
    c.content = c.content[idx]
  end

  return idx
end

function table_stats_create(labels::Vector{TeX_String}, data::Vector{Statistics_Column};
  label_alignment::String="l",
  label_header::TeX_String=TeX_String("Labels"),
  label_totals::TeX_String=TeX_String("Total"),
  show_totals::Bool=true,
  cmidrules::Bool=true,
  midrules::Bool=false,
  longtable::Bool=false,
  n_cols::Int=1
)

  rules_base = TeX_Rule[TeX_Rule("\\toprule", 1)]

  content_vectors = getproperty.(data, :content)
  content_vectors_chunked = split_vector.(content_vectors, n_cols)

  ## TODO: Fix the chunking so that they are next to each other. (13.04.2025,
  #22:47)
  labels_chunked = split_vector_alternating(labels, n_cols)
  chunk_len_max = ceil(Int, length(first(content_vectors)) / n_cols)

  columns_tmp = []
  aligns_tmp = []
  for k in 1:n_cols
    if !show_totals
      ## Neither aligns nor content contain totals:
      columns = Vector{Vector{TeX_String}}(undef, length(data) + 1)
      aligns = Vector{String}(undef, length(data) + 1)
      columns[1] = labels_chunked[k]
      aligns[1] = label_alignment
      for (i, c) in enumerate(data)
        ## TODO: The print function should get the complete content,
        #not just the current column... (13.04.2025, 21:56)
        columns[i+1] = c.print(content_vectors_chunked[i][k])
        aligns[i+1] = c.alignment(content_vectors_chunked[i][k])
      end
    else
      ## Neither aligns nor content contain totals:
      columns = Vector{Vector{TeX_String}}(undef, length(data) + 1)
      aligns = Vector{String}(undef, length(data) + 1)
      columns[1] = vcat(labels_chunked[k], label_totals)
      aligns[1] = label_alignment
      for (i, c) in enumerate(data)
        total_current = c.total(content_vectors_chunked[i][k])
        columns[i+1] = c.print(vcat(content_vectors_chunked[i][k], total_current))
        aligns[i+1] = c.alignment(vcat(content_vectors_chunked[i][k], total_current))
      end
    end

    push!(columns_tmp, columns)
    push!(aligns_tmp, aligns)
  end

  columns = reduce(vcat, columns_tmp)
  aligns = reduce(vcat, aligns_tmp)

  ## Headers:
  ## NOTE: I assume for now that the headers have the same length throughout. (28.02.2025, 09:21)
  header_matrix_tmp = []
  for k in 1:n_cols
    push!(header_matrix_tmp, stack(getproperty.(data, :label)))
  end
  header_matrix = reduce(hcat, header_matrix_tmp)
  h_r, h_c = size(header_matrix)

  ## TODO: Add cmidrules then finished.
  ## Add Cmidrule:
  rules_cmid = TeX_Rule[]
  if cmidrules
    for k in 1:size(header_matrix, 1)
      row_current = mark_consecutive_same(header_matrix[k:k, :], ((v, l) -> (TeX_String("\\multicolumn{$(l)}{c}{$(v)}"))), (v, l) -> (TeX_String("")))
      header_matrix[k:k, :] = row_current

      for s in find_segments(vec(getproperty.(row_current, :content)))
        s_r = s .+ 1
        push!(rules_cmid, TeX_Rule("\\cmidrule(lr){$(s_r[1])-$(s_r[2])}", k + 1))
      end
    end
  else
    if midrules
      push!(rules_cmid, TeX_Rule("\\midrule", h_r + 1))
    end
  end

  ## Create cells:
  if all(isempty.(header_matrix))
    header_cells = TeX_Cell[]
  else
    header_rows = map(r -> r[.!isempty.(r)], eachrow(header_matrix))
    header_cells = cells_create(vcat.(TeX_String(""), header_rows))
  end

  ## Pad the columns:
  columns_padded = copy(columns)
  for i in eachindex(columns_padded)
    if length(columns_padded[i]) < chunk_len_max
      padding_needed = chunk_len_max - length(columns_padded[i])

      columns_padded[i] = vcat(columns_padded[i], fill(TeX.TeX_String(""), padding_needed))
    end
  end

  tex_matrix = stack(columns_padded)
  cells_body = cells_create(tex_matrix, h_r + 1, " & ", "\\\\\n")

  r_body, _ = size(tex_matrix)

  ## Create Tabular:
  if !longtable
    cells_all = vcat(header_cells, cells_body)

    ## Rules:
    ## NOTE: This should not be here but with show_totals... (12.04.2025, 10:52)
    #
    if show_totals
      push!(rules_base, TeX_Rule("\\midrule", r_body + h_r + 0))
    end
    push!(rules_base, TeX_Rule("\\bottomrule", r_body + h_r + 1))

    tbl = TeX_Tabular(
      aligns,
      cells_all,
      vcat(rules_base, rules_cmid),
      "t"
    )
  else
    header_row = cells_rules_write(header_cells, rules_cmid)

    longtable_header = string(
      "\\toprule\n",
      header_row,
      "\\endfirsthead\n",
      "\\multicolumn{$(h_c + n_cols)}{@{}l}{\\ldots\\ \\small continued}\\\\\n",
      "\\midrule\n",
      header_row,
      "\\endhead\n",
      "\\midrule\n",
      "\\multicolumn{$(h_c + n_cols)}{r@{}}{\\small continued\\ldots}\\\\\n",
      "\\endfoot\n",
      "\\bottomrule\n",
      "\\endlastfoot\n"
    )

    cell_header = TeX.TeX_Cell(TeX.TeX_String(longtable_header), "\n", 0, 1)

    tbl = TeX_Longtable(
      aligns,
      vcat(cell_header, cells_body),
      show_totals ? TeX_Rule[TeX_Rule("\\midrule", r_body + h_r + 0)] : TeX_Rule[]
    )
  end

  return tbl
end

function find_segments(vec::Vector{String})
  segments = Tuple{Int,Int}[]
  n = length(vec)

  # Find all indices of non-empty strings
  non_empty_indices = findall(s -> s != "", vec)

  if isempty(non_empty_indices)
    return segments
  end

  # Process each non-empty string
  for i in 1:length(non_empty_indices)
    start = non_empty_indices[i]

    # Find where this segment ends (right before the next non-empty string)
    if i < length(non_empty_indices)
      endidx = non_empty_indices[i+1] - 1
    else
      # For the last non-empty string, the segment extends to the end of the vector
      endidx = n
    end

    push!(segments, (start, endidx))
  end

  return segments
end

## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Exports
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Base:
export TeX_String, TeX_Cell, TeX_Rule, TeX_Tabular, TeX_Longtable
export tex, tex_compile
export aligns_determine

## Extensions:
export Model_Column, table_model_create
export Statistics_Column, table_stats_create, stat_set!, stat_sort!


## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
## Module End
## - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
end
