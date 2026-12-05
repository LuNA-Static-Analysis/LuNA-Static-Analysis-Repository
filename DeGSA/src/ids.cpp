#include "ids.hpp"
#include "json_reporter.cpp"
#include "index_comparison.hpp"

//todo check if this is true
int Identifier::getLine() const{
    if (m_vertex != nullptr){
        return m_vertex->getLine();
    } else {
        return -1;
    }
}

void Identifier::calculateValueType(){
    if (m_reference != nullptr)
        m_valueType = m_reference->getValueType();
    else
        m_valueType = nonCalculatable;
}

void BaseDFName::markAsUse(Vertex* vertex, int position, int size, AccessContext context){
    std::cout << "Base DF name " << m_name << " is being marked as used" << std::endl;
    recordIndexRole(size, vertex, position, context.isInsideIndex);
    _data.addUse(vertex, size, position);
}

void BaseDFName::markAsDef(Vertex* vertex, int position, int size, AccessContext context){
    std::cout << "Base DF name " << m_name << " is being marked as defined" << std::endl;
    _data.addDef(vertex, size, position);
}

void BaseDFName::collectIndexedDFs() {
    indexedDFs.clear();
    for (auto df : candidates) {
        if (!df->accesses.sites.empty()) indexedDFs.emplace(df, df->accesses);
    }
}

void BaseDFName::printIndexedDFs(std::ostream& output) const {
    output << "Base " << m_name << " (declared at line " << _line << "): "
           << indexedDFs.size() << " object(s)\n";
    for (const auto& [df, access] : indexedDFs) {
        output << "  " << df << " " << m_name;
        for (auto index : df->_expressionsVector) {
            output << "[" << index->getASTExpr()->to_string() << "]";
        }
        output << " ";
        if (access.kind == useAndDef) output << "used and defined";
        else output << (access.kind == use ? "used" : "defined");
        output << '\n';
        for (const auto& site : access.sites) {
            output << "    " << (site.kind == useAndDef ? "used and defined" : site.kind == use ? "used" : "defined")
                   << " at vertex " << site.vertex << " (" << site.vertex->getName()
                   << ", line " << site.vertex->getLine() << "), position " << site.position << '\n';
        }
    }
}

void IndexedDFName::recordSite(AccessSite site, UseDef kind) {
    if (accesses.sites.empty()) accesses.kind = kind;
    else if (accesses.kind != kind) accesses.kind = useAndDef;
    for (auto& existing : accesses.sites) {
        if (existing.vertex == site.vertex && existing.position == site.position) {
            if (existing.kind != kind) existing.kind = useAndDef;
            return;
        }
    }
    accesses.sites.push_back({site.vertex, site.position, kind});
}

IndexedDFName* IndexedDFName::resolveAccess() {
    if (dynamic_cast<BaseDFName*>(_base)) return this;
    if (resolvedAccess) return resolvedAccess.get();

    // Collect the index groups from the access back to its declaration.
    std::vector<IndexedDFName*> groups{this};
    Identifier* root = _base;
    while (root && root->getReference()) {
        root = root->getReference()->getAsIdentifier();
        if (auto indexed = dynamic_cast<IndexedDFName*>(root)) {
            groups.push_back(indexed);
            root = indexed->_base;
        }
    }
    auto base = dynamic_cast<BaseDFName*>(root);
    if (!base) return nullptr;
    std::vector<Expression*> indices;
    for (auto it = groups.rbegin(); it != groups.rend(); ++it) {
        const auto& group = (*it)->_expressionsVector;
        indices.insert(indices.end(), group.begin(), group.end());
    }
    resolvedAccess = std::make_unique<IndexedDFName>(base->getName(), m_vertex, base, std::move(indices));
    return resolvedAccess.get();
}

void IndexedDFName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    if (size == 0) context.resolved = resolveAccess();
    if (context.resolved && dynamic_cast<BaseDFName*>(_base)) {
        context.resolved->recordSite({currentVertex, position}, use);
        for (auto site = context.forwarded; site; site = site->parent)
            context.resolved->recordSite(site->site, use);
    }
    std::cout << "Indexed DF name " << m_name << " of size " << _expressionsVector.size() << " is being marked as used" << std::endl;
    for (auto exp: _expressionsVector){
        if (exp == nullptr){
            std::cout << "INTERNAL ERROR: encountered nullptr Expression at IndexedDFName.markAsUse()" << std::endl;
        } else {
            exp->markAsUse(currentVertex, position, 0, {context.forwarded, nullptr, true}); // zero because these are expressions inside indices, they do not stack indices count from the parent
        }
    }
    if (_base != nullptr)
        _base->markAsUse(currentVertex, position, size + _expressionsVector.size(), context);
    else
        std::cout << "INTERNAL ERROR: markAsDef encountered nullptr base of an IndexedDF" << std::endl;
}

void IndexedDFName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    if (size == 0) context.resolved = resolveAccess();
    if (context.resolved && dynamic_cast<BaseDFName*>(_base)) {
        context.resolved->recordSite({currentVertex, position}, def);
        for (auto site = context.forwarded; site; site = site->parent)
            context.resolved->recordSite(site->site, def);
    }
    std::cout << "Indexed DF name " << m_name << " of size " << _expressionsVector.size() << " is being marked as defined" << std::endl;
    for (auto exp: _expressionsVector){
        if (exp == nullptr){
            std::cout << "INTERNAL ERROR: encountered nullptr Expression at IndexedDFName.markAsDef()" << std::endl;
        } else {
            exp->markAsUse(currentVertex, position, 0, {context.forwarded, nullptr, true}); // zero because these are expressions inside indices, they do not stack indices count from the parent
        }
    }
    if (_base != nullptr)
        _base->markAsDef(currentVertex, position, size + _expressionsVector.size(), context);
    else
        std::cout << "INTERNAL ERROR: markAsDef encountered nullptr base of an IndexedDF" << std::endl;
}

bool IndexedDFName::isIndexable() {
    return true;
}

IndexedDFName::IndexedDFName(std::string name, Vertex* currentVertex, Identifier* base, std::vector<Expression*> expressionsVector) : 
    Identifier(name, nullptr, currentVertex, indexedDFNameClass, notCalculated /*todo when to init it accurately?*/) {

    if (
        (base->getClass() == baseDFNameClass) ||
        (base->getClass() == letNameClass) ||
        (base->getClass() == mutableArgNameClass)
    ){
        _base = base;
    } else {
        _base = nullptr;
        JsonReporter::createSYN11(name, currentVertex);
        std::cout << "INTERNAL ERROR: indexation of an unsuitable Identifier" << std::endl;
    }

    _expressionsVector = std::move(expressionsVector);
    if (auto declaration = dynamic_cast<BaseDFName*>(_base)) {
        declaration->candidates.push_back(this);
    }
}

Expression* ForIteratorName::getLeftBorder(){
    if (m_vertex == nullptr){
        return nullptr;
    } else {
        return dynamic_cast<ForVertex*>(m_vertex)->getLeftBorder();
    }
}

Expression* ForIteratorName::getRightBorder(){
    if (m_vertex == nullptr){
        return nullptr;
    } else {
        return dynamic_cast<ForVertex*>(m_vertex)->getRightBorder();
    }
}

void ForIteratorName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "For iterator " << m_name << " is being marked as used" << std::endl;
    // size is of no importance as iterator can not be indexed
    recordIndexRole(0, currentVertex, position, context.isInsideIndex);
    for (auto entry : _aUseVector) {
        if (entry.first == currentVertex && entry.second == position) {
            std::cout << "INTERNAL ERROR: for iterator " << m_name << " is being marked as used by the same vertex and position as before" << std::endl;
            return;
        }
    }
    _aUseVector.push_back(std::make_pair(currentVertex, position));
}

void ForIteratorName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "INTERNAL ERROR: for iterator " << m_name << " is being marked as defined" << std::endl;
    // error (iterator should be marked as defined at the time of a ForVertex creation)
    JsonReporter::createSYN1(m_name, currentVertex, nullptr);
}

Expression* WhileIteratorName::getConditionExpr(){
    if (m_vertex == nullptr){
        return nullptr;
    } else {
        return dynamic_cast<WhileVertex*>(m_vertex)->getConditionExpr();
    }
}

Expression* WhileIteratorName::getStartExpr(){
    if (m_vertex == nullptr){
        return nullptr;
    } else {
        return dynamic_cast<WhileVertex*>(m_vertex)->getStartExpr();
    }
}

void WhileIteratorName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "While iterator " << m_name << " is being marked as used" << std::endl;
    // size is of no importance as iterator can not be indexed
    recordIndexRole(0, currentVertex, position, context.isInsideIndex);
    for (auto entry : _aUseVector) {
        if (entry.first == currentVertex && entry.second == position) {
            std::cout << "INTERNAL ERROR: while iterator " << m_name << " is being marked as used by the same vertex and position as before" << std::endl;
            return;
        }
    }
    _aUseVector.push_back(std::make_pair(currentVertex, position));
}

void WhileIteratorName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "INTERNAL ERROR: while iterator " << m_name << " is being marked as defined" << std::endl;
    // error (iterator should be marked as defined at the time of a WhileVertex creation)
    JsonReporter::createSYN1(m_name, currentVertex, nullptr);
}

void LetName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Let name " << m_name << " is being marked as used" << std::endl;
    m_reference->markAsUse(currentVertex, position, size, context);
}

void LetName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Let name " << m_name << " is being marked as defined" << std::endl;
    m_reference->markAsDef(currentVertex, position, size, context);
}

void MutableArgName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Mutable arg name name " << m_name << " is being marked as used" << std::endl;
    if (m_reference != nullptr)
        m_reference->markAsUse(currentVertex, position, size, context);
    else
        std::cout << "INTERNAL ERROR: nullptr at m_reference marking as used in a mutable arg name" << std::endl;
}

void MutableArgName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Mutable arg name name " << m_name << " is being marked as defined" << std::endl;
    if (m_reference != nullptr)
        m_reference->markAsDef(currentVertex, position, size, context);
    else
        std::cout << "INTERNAL ERROR: nullptr at m_reference marking as defined in a mutable arg name" << std::endl;
}

void ImmutableArgName::markAsUse(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Immutable arg name " << m_name << " is being marked as used" << std::endl;
    if (m_reference != nullptr)
        m_reference->markAsUse(currentVertex, position, size, context);
    else
        std::cout << "INTERNAL ERROR: nullptr at m_reference marking as used in an immutable arg name" << std::endl;
}

void ImmutableArgName::markAsDef(Vertex* currentVertex, int position, int size, AccessContext context){
    std::cout << "Immutable arg name " << m_name << " is being marked as defined" << std::endl;
    //todo
    JsonReporter::createSYN1(m_name, currentVertex, nullptr);
}

// it is used inside Expression constructor when engaging indexed name
//todo perhaps don't use that and use just constructor
IndexedDFName* parseIndexedDFExpression(expr* expression, std::map<std::string, Identifier*> nameTable, int line,
    Vertex* currentVertex){

    // expression could be either simple or a complex DF
    int indices = -1;
    std::string baseName;
    // complexDF is used to avoid corrupting expression object
    expr* complexDF = expression; // in our terms every DF based on a baseName is complex
    while(true){
        indices++;
        if (dynamic_cast<complex_id*>(complexDF) == nullptr){ // base name found (no indices)
            baseName = complexDF->to_string();
            break;
        } else {
            complexDF = dynamic_cast<complex_id*>(complexDF)->id_; // still has indices
        }
    }

    // now create an IndexedDFName and initialize it
    std::vector<Expression*> expressionsVector(indices);
    complex_id* newComplexDF = dynamic_cast<complex_id*>(expression);
    for (int i = 0; i < indices; i++){
        expressionsVector[indices - i - 1] = new Expression(newComplexDF->expr_, nameTable, currentVertex);
        newComplexDF = dynamic_cast<complex_id*>(newComplexDF->id_);
    }
    auto base = nameTable.find(baseName);
    if (base != nameTable.end()){
        if (auto alias = dynamic_cast<LetName*>(base->second)) {
            alias->markReferenced();
        }
        if (base->second->isIndexable()){
            IndexedDFName* temp = new IndexedDFName(baseName, currentVertex, base->second, expressionsVector);
            std::cout << "Created new IndexedDFName object with base name " << baseName << " and expressionsVector: ";
            std::cout << std::flush;
            for (auto e: temp->getExpressionsVector()){
                std::cout << e->getASTExpr()->to_string() << " " << std::flush;
            }
            std::cout << std::endl;
        return temp;
        } else {
            std::cout << "INTERNAL ERROR: aborted creating new IndexedDFName object -- base is not indexable: " << baseName << std::endl;
            //std::string report = "ERROR: not indexable name \"" + baseName + "\" indexed at line " + std::to_string(line) + "\n";
            //todo
            JsonReporter::createSYN11(baseName, currentVertex);
            return nullptr;
        }
    } else {
        JsonReporter::reportNameAt("SYN9", baseName, currentVertex->getFileName(),
                                   complexDF->line_, currentVertex->getName());
        return nullptr;
    }
}
