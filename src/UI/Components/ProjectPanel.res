// Projects management panel: create, edit, archive, delete (inline confirm), and open project tasks.

open Types

type projectFormValues = {
  name: string,
  description: string,
  color: string,
  archived: bool,
}

type editorState =
  | Closed
  | Creating
  | Editing(project)

let palette: array<(string, string)> = [
  ("#245A8E", "Lapis"),
  ("#1B6E73", "Turquoise"),
  ("#B4691E", "Saffron"),
  ("#8F3F5B", "Pomegranate"),
  ("#2E673E", "Pistachio"),
  ("#634A8C", "Lilac"),
  ("#54667D", "Slate"),
]

let emptyForm: projectFormValues = {
  name: "",
  description: "",
  color: "#245A8E",
  archived: false,
}

let formFromProject = (p: project): projectFormValues => {
  name: p.name,
  description: p.description,
  color: p.color,
  archived: p.archived,
}

@react.component
let make = (
  ~projects: array<project>,
  ~appState: AppState.t,
  ~selectedProjectId: option<string>,
  ~busy: bool,
  ~onSelectProject: option<string> => unit,
  ~onCreateProject: (~name: string, ~description: string, ~color: string, ~onSuccess: unit => unit) => unit,
  ~onUpdateProject: (~projectId: string, ~name: string, ~description: string, ~color: string, ~archived: bool, ~onSuccess: unit => unit) => unit,
  ~onDeleteProject: (~projectId: string, ~onSuccess: unit => unit) => unit,
) => {
  let (editor, setEditor) = React.useState(() => Closed)
  let (formValues, setFormValues) = React.useState(() => emptyForm)
  let (confirmDeleteId, setConfirmDeleteId) = React.useState(() => (None: option<string>))

  let openCreate = () => {
    setFormValues(_ => emptyForm)
    setConfirmDeleteId(_ => None)
    setEditor(_ => Creating)
  }

  let openEdit = (p: project) => {
    setFormValues(_ => formFromProject(p))
    setConfirmDeleteId(_ => None)
    setEditor(_ => Editing(p))
  }

  let handleSubmit = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    switch editor {
    | Creating =>
      onCreateProject(
        ~name=formValues.name,
        ~description=formValues.description,
        ~color=formValues.color,
        ~onSuccess=() => setEditor(_ => Closed),
      )
    | Editing(existing) =>
      onUpdateProject(
        ~projectId=existing.id,
        ~name=formValues.name,
        ~description=formValues.description,
        ~color=formValues.color,
        ~archived=formValues.archived,
        ~onSuccess=() => setEditor(_ => Closed),
      )
    | Closed => ()
    }
  }

  let renderForm = () =>
    switch editor {
    | Closed => React.null
    | Creating | Editing(_) =>
      let heading = switch editor {
      | Creating => "New Project"
      | _ => "Edit Project"
      }
      let submitLabel = switch editor {
      | Creating => "Create Project"
      | _ => "Save Project"
      }
      <form className="editor-panel" onSubmit={handleSubmit}>
        <div className="editor-header">
          <h2 className="editor-title"> {React.string(heading)} </h2>
          <button type_="button" className="btn btn-ghost" onClick={_ => setEditor(_ => Closed)}>
            {React.string("Close")}
          </button>
        </div>

        <div className="form-grid">
          <div className="form-field form-field-full">
            <label className="form-label" htmlFor="project-name">
              {React.string("Project name")}
            </label>
            <input
              id="project-name"
              className="form-input"
              type_="text"
              required={true}
              autoFocus={true}
              placeholder="e.g. Q1 Product Release"
              value={formValues.name}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setFormValues(prev => {...prev, name: v})
              }}
            />
          </div>

          <div className="form-field form-field-full">
            <label className="form-label" htmlFor="project-description">
              {React.string("Description")}
            </label>
            <textarea
              id="project-description"
              className="form-textarea"
              placeholder="Optional scope or outcome for this area of work"
              value={formValues.description}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setFormValues(prev => {...prev, description: v})
              }}
            />
          </div>

          <div className="form-field form-field-full">
            <span className="form-label"> {React.string("Color")} </span>
            <div className="color-swatches" role="radiogroup" ariaLabel="Project color">
              {palette
              ->Array.map(((hex, label)) => {
                let selected = String.toUpperCase(formValues.color) == String.toUpperCase(hex)
                <button
                  key={hex}
                  type_="button"
                  role="radio"
                  ariaChecked={selected ? #"true" : #"false"}
                  ariaLabel={label}
                  className={selected ? "color-swatch is-selected" : "color-swatch"}
                  onClick={_ => setFormValues(prev => {...prev, color: hex})}
                >
                  <span className="color-swatch-fill" style={{backgroundColor: hex}} />
                  <span> {React.string(label)} </span>
                </button>
              })
              ->React.array}
            </div>
          </div>
        </div>

        <div className="form-actions">
          <button
            type_="button"
            className="btn btn-secondary"
            onClick={_ => setEditor(_ => Closed)}
          >
            {React.string("Cancel")}
          </button>
          <button type_="submit" className="btn btn-primary" disabled={busy}>
            {React.string(busy ? "Saving..." : submitLabel)}
          </button>
        </div>
      </form>
    }

  <>
    <div className="filter-bar">
      <span className="summary-meta tabular">
        {React.string(
          `${Int.toString(Array.length(projects))} total · ${Int.toString(projects->Array.filter(p => !p.archived)->Array.length)} active`,
        )}
      </span>
      <button type_="button" className="btn btn-secondary" disabled={busy} onClick={_ => openCreate()}>
        {React.string("New Project")}
      </button>
    </div>

    {renderForm()}

    {if Array.length(projects) == 0 {
      <div className="list-surface">
        <div className="empty-state">
          <h3 className="empty-title"> {React.string("No projects yet")} </h3>
          <p className="empty-copy">
            {React.string("Create a project to group related tasks and keep long-running work organized.")}
          </p>
          <button type_="button" className="btn btn-primary" onClick={_ => openCreate()}>
            {React.string("Create First Project")}
          </button>
        </div>
      </div>
    } else {
      <div className="list-surface">
        {projects
        ->Array.map(project => {
          let (openCount, doneCount) = Queries.projectTaskCounts(appState, ~projectId=project.id)
          let linkedTotal = openCount + doneCount
          let isSelected = selectedProjectId == Some(project.id)
          let isConfirming = confirmDeleteId == Some(project.id)
          let sep = <span className="meta-sep" ariaHidden={true}> {React.string("·")} </span>

          <div
            key={project.id}
            className={isSelected ? "project-row is-selected" : "project-row"}
          >
            <div className="project-main">
              <button
                type_="button"
                className="project-select-btn"
                onClick={_ => onSelectProject(isSelected ? None : Some(project.id))}
              >
                <span
                  className="project-marker"
                  ariaHidden={true}
                  style={{backgroundColor: project.color}}
                />
                <span className={project.archived ? "project-name is-archived" : "project-name"}>
                  {React.string(project.name)}
                </span>
              </button>

              {if String.length(project.description) > 0 {
                <p className="task-desc"> {React.string(project.description)} </p>
              } else {
                React.null
              }}

              <div className="task-meta">
                <span> {React.string(project.archived ? "Archived" : "Active")} </span>
                {sep}
                <span className="tabular">
                  {React.string(`${Int.toString(openCount)} open`)}
                </span>
                {sep}
                <span className="tabular">
                  {React.string(`${Int.toString(doneCount)} done`)}
                </span>
                {if isSelected {
                  <>
                    {sep}
                    <span> {React.string("Showing tasks below")} </span>
                  </>
                } else {
                  React.null
                }}
              </div>
            </div>

            <div className="task-actions">
              {if isConfirming {
                <div className="confirm-inline">
                  <span className="confirm-text">
                    {React.string(
                      linkedTotal == 0
                        ? "Delete project?"
                        : `Unlink ${Int.toString(linkedTotal)} task(s) and delete?`,
                    )}
                  </span>
                  <button
                    type_="button"
                    className="btn btn-danger-ghost"
                    disabled={busy}
                    onClick={_ => {
                      onDeleteProject(
                        ~projectId=project.id,
                        ~onSuccess=() => {
                          setConfirmDeleteId(_ => None)
                          if isSelected {
                            onSelectProject(None)
                          }
                        },
                      )
                    }}
                  >
                    {React.string("Confirm")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={busy}
                    onClick={_ => setConfirmDeleteId(_ => None)}
                  >
                    {React.string("Cancel")}
                  </button>
                </div>
              } else {
                <>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={busy}
                    onClick={_ => onSelectProject(isSelected ? None : Some(project.id))}
                  >
                    {React.string(isSelected ? "Hide Tasks" : "View Tasks")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={busy}
                    onClick={_ => openEdit(project)}
                  >
                    {React.string("Edit")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={busy}
                    onClick={_ =>
                      onUpdateProject(
                        ~projectId=project.id,
                        ~name=project.name,
                        ~description=project.description,
                        ~color=project.color,
                        ~archived=!project.archived,
                        ~onSuccess=() => (),
                      )
                    }
                  >
                    {React.string(project.archived ? "Unarchive" : "Archive")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-danger-ghost"
                    disabled={busy}
                    onClick={_ => setConfirmDeleteId(_ => Some(project.id))}
                  >
                    {React.string("Delete")}
                  </button>
                </>
              }}
            </div>
          </div>
        })
        ->React.array}
      </div>
    }}
  </>
}
