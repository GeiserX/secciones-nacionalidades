import CoreSpotlight
import Foundation
import UniformTypeIdentifiers

/// Puts the provinces and the main views in the system search.
/// The identifier of each item is the route that the web app opens.
enum SpotlightIndexer {
    /// Increase it when the indexed content changes.
    private static let contentVersion = 1
    private static let versionKey = "spotlightIndexVersion"
    private static let domain = "io.github.geiserx.foreigninsight.routes"

    static func indexIfNeeded() {
        guard CSSearchableIndex.isIndexingAvailable() else { return }
        // The build number is included because a restored backup brings the
        // UserDefaults but not the index: the next update then rebuilds it.
        let build = Bundle.main.object(forInfoDictionaryKey: "CFBundleVersion") as? String ?? ""
        let version = "\(contentVersion)-\(build)"
        guard UserDefaults.standard.string(forKey: versionKey) != version else { return }

        let items = makeItems()
        let index = CSSearchableIndex.default()
        index.deleteSearchableItems(withDomainIdentifiers: [domain]) { error in
            guard error == nil else { return } // the next launch tries again
            index.indexSearchableItems(items) { error in
                guard error == nil else { return }
                UserDefaults.standard.set(version, forKey: versionKey)
            }
        }
    }

    /// The route of a tapped search result, or nil for any other activity.
    static func route(from activity: NSUserActivity) -> String? {
        guard activity.activityType == CSSearchableItemActionType else { return nil }
        return activity.userInfo?[CSSearchableItemActivityIdentifier] as? String
    }

    private static func makeItems() -> [CSSearchableItem] {
        let actions = [
            item(route: "history", title: "Evolución histórica",
                 description: "Cómo ha cambiado la población por nacionalidad, año a año.",
                 keywords: ["evolución", "historia", "gráfico", "población"]),
            item(route: "spain", title: "Mapa de España",
                 description: "Las provincias de España por nacionalidad de sus habitantes.",
                 keywords: ["mapa", "España", "provincias", "población"]),
            item(route: "locate", title: "Mi sección censal",
                 description: "Encuentra en el mapa la sección censal donde estás.",
                 keywords: ["ubicación", "barrio", "censo", "cerca de mí"]),
        ]
        let provinces = SpanishProvinces.all.map { province in
            item(route: province.route, title: province.name,
                 description: "Nacionalidades por sección censal en \(province.name).",
                 keywords: province.allNames + ["provincia", "nacionalidades", "censo", "extranjeros"])
        }
        return actions + provinces
    }

    private static func item(route: String, title: String, description: String, keywords: [String]) -> CSSearchableItem {
        let attributes = CSSearchableItemAttributeSet(contentType: .content)
        attributes.title = title
        attributes.contentDescription = description
        attributes.keywords = keywords
        let item = CSSearchableItem(uniqueIdentifier: route, domainIdentifier: domain, attributeSet: attributes)
        // By default an item expires after a month, and it would not be indexed again.
        item.expirationDate = .distantFuture
        return item
    }
}
