import AppIntents
import Foundation

extension Notification.Name {
    /// Posted on the main thread when there is a new route in `PendingRoute`.
    static let mapaNavigateRoute = Notification.Name("MapaNavigateRoute")
}

/// Holds the route that Siri, Shortcuts or Spotlight asked for until the web view can open it.
@MainActor
final class PendingRoute {
    static let shared = PendingRoute()

    private(set) var route: String?

    private init() {}

    func request(_ route: String) {
        guard Self.isKnown(route) else { return }
        self.route = route
        NotificationCenter.default.post(name: .mapaNavigateRoute, object: nil)
    }

    func clear() {
        route = nil
    }

    /// Keeps a route that could not be delivered, without announcing it: the next page load picks it up.
    func restore(_ route: String) {
        self.route = route
    }

    private static func isKnown(_ route: String) -> Bool {
        ["spain", "history", "locate"].contains(route) || SpanishProvinces.all.contains { $0.route == route }
    }
}

@available(iOS 16.0, *)
struct ProvinceAppEntity: AppEntity {
    static var typeDisplayRepresentation: TypeDisplayRepresentation = "Provincia"
    static var defaultQuery = ProvinceQuery()

    /// The INE code of the province.
    let id: String
    let name: String

    var displayRepresentation: DisplayRepresentation {
        DisplayRepresentation(title: "\(name)")
    }

    init(_ province: SpanishProvince) {
        id = province.code
        name = province.name
    }
}

@available(iOS 16.0, *)
struct ProvinceQuery: EntityStringQuery {
    func entities(for identifiers: [ProvinceAppEntity.ID]) async throws -> [ProvinceAppEntity] {
        SpanishProvinces.all.filter { identifiers.contains($0.code) }.map(ProvinceAppEntity.init)
    }

    func entities(matching string: String) async throws -> [ProvinceAppEntity] {
        SpanishProvinces.matching(string).map(ProvinceAppEntity.init)
    }

    func suggestedEntities() async throws -> [ProvinceAppEntity] {
        SpanishProvinces.all.map(ProvinceAppEntity.init)
    }
}

@available(iOS 16.0, *)
struct OpenProvinceIntent: AppIntent {
    static var title: LocalizedStringResource = "Abrir provincia en el mapa"
    static var description = IntentDescription("Abre el mapa de secciones censales de una provincia.")
    static var openAppWhenRun = true

    @Parameter(title: "Provincia", requestValueDialog: "¿Qué provincia quieres ver?")
    var province: ProvinceAppEntity

    static var parameterSummary: some ParameterSummary {
        Summary("Abrir \(\.$province) en el mapa")
    }

    @MainActor
    func perform() async throws -> some IntentResult {
        PendingRoute.shared.request("sections/p=\(province.id)")
        return .result()
    }
}

@available(iOS 16.0, *)
struct LocateMySectionIntent: AppIntent {
    static var title: LocalizedStringResource = "Encontrar mi sección censal"
    static var description = IntentDescription("Muestra en el mapa la sección censal donde estás.")
    static var openAppWhenRun = true

    @MainActor
    func perform() async throws -> some IntentResult {
        PendingRoute.shared.request("locate")
        return .result()
    }
}

@available(iOS 16.0, *)
struct OpenEvolutionIntent: AppIntent {
    static var title: LocalizedStringResource = "Ver evolución histórica"
    static var description = IntentDescription("Abre la evolución de la población por nacionalidad.")
    static var openAppWhenRun = true

    @MainActor
    func perform() async throws -> some IntentResult {
        PendingRoute.shared.request("history")
        return .result()
    }
}

@available(iOS 16.0, *)
struct MapaShortcutsProvider: AppShortcutsProvider {
    @AppShortcutsBuilder
    static var appShortcuts: [AppShortcut] {
        AppShortcut(
            intent: OpenProvinceIntent(),
            phrases: [
                "Abrir una provincia en \(.applicationName)",
                "Abre \(\.$province) en \(.applicationName)",
                "Muestra \(\.$province) en \(.applicationName)",
            ],
            shortTitle: "Abrir provincia",
            systemImageName: "map"
        )
        AppShortcut(
            intent: LocateMySectionIntent(),
            phrases: [
                "Encuentra mi sección censal en \(.applicationName)",
                "Dónde estoy en \(.applicationName)",
                "Muestra mi barrio en \(.applicationName)",
            ],
            shortTitle: "Mi sección censal",
            systemImageName: "location"
        )
        AppShortcut(
            intent: OpenEvolutionIntent(),
            phrases: [
                "Muestra la evolución histórica en \(.applicationName)",
                "Abre la evolución de \(.applicationName)",
            ],
            shortTitle: "Evolución histórica",
            systemImageName: "chart.line.uptrend.xyaxis"
        )
    }
}
