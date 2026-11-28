#pragma once

#include <vector>
#include <string>

#include "declaration.hpp"

class Vertex;

class Identifier;

class BaseDFName;
class IndexedDFName;

struct AccessSite {
    Vertex* vertex;
    int position;
};

struct ForwardedSite {
    AccessSite site;
    const ForwardedSite* parent;
};

// Passed by value while following an operand through let and sub bindings.
struct AccessContext {
    const ForwardedSite* forwarded = nullptr;
    IndexedDFName* resolved = nullptr;
    bool isInsideIndex = false;
};

std::set<BaseDFName*> BASENAMES = {}; // all names declared after the keyword "df"
std::vector<Vertex*> VERTICES = {};
std::map<std::string, CFDeclaration*> CFDECLARATIONS = {};

void logInternalError(std::string message)
{
    std::cout << "INTERNAL ERROR: " << message << std::endl;
}
