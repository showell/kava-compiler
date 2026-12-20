let writes_types (reader : Reader_facts.t) : bool = reader.typed_names <> [] || reader.typed_makes <> [] || reader.signatures <> []
