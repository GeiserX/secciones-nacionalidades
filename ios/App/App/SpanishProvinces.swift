import Foundation

/// A Spanish province, identified by its INE code.
struct SpanishProvince {
    let code: String
    /// The everyday name, as people say it to Siri or type it in Spotlight.
    let name: String
    /// The name in `public/data/meta.json`, when it is written differently.
    let officialName: String
    /// Other names people search for.
    let aliases: [String]

    init(_ code: String, _ name: String, official: String? = nil, aliases: [String] = []) {
        self.code = code
        self.name = name
        self.officialName = official ?? name
        self.aliases = aliases
    }

    /// The route the web app opens for this province.
    var route: String { "sections/p=\(code)" }

    var allNames: [String] {
        (officialName == name ? [name] : [name, officialName]) + aliases
    }
}

/// The 50 provinces plus Ceuta and Melilla. The codes and official names match `public/data/meta.json`.
enum SpanishProvinces {
    static let all: [SpanishProvince] = [
        SpanishProvince("01", "Álava", official: "Araba/Álava"),
        SpanishProvince("02", "Albacete"),
        SpanishProvince("03", "Alicante", official: "Alicante/Alacant"),
        SpanishProvince("04", "Almería"),
        SpanishProvince("05", "Ávila"),
        SpanishProvince("06", "Badajoz"),
        SpanishProvince("07", "Islas Baleares", official: "Balears, Illes", aliases: ["Illes Balears", "Mallorca", "Menorca", "Ibiza"]),
        SpanishProvince("08", "Barcelona"),
        SpanishProvince("09", "Burgos"),
        SpanishProvince("10", "Cáceres"),
        SpanishProvince("11", "Cádiz"),
        SpanishProvince("12", "Castellón", official: "Castellón/Castelló"),
        SpanishProvince("13", "Ciudad Real"),
        SpanishProvince("14", "Córdoba"),
        SpanishProvince("15", "A Coruña", official: "Coruña, A", aliases: ["La Coruña"]),
        SpanishProvince("16", "Cuenca"),
        SpanishProvince("17", "Girona", aliases: ["Gerona"]),
        SpanishProvince("18", "Granada"),
        SpanishProvince("19", "Guadalajara"),
        SpanishProvince("20", "Gipuzkoa", aliases: ["Guipúzcoa"]),
        SpanishProvince("21", "Huelva"),
        SpanishProvince("22", "Huesca"),
        SpanishProvince("23", "Jaén"),
        SpanishProvince("24", "León"),
        SpanishProvince("25", "Lleida", aliases: ["Lérida"]),
        SpanishProvince("26", "La Rioja", official: "Rioja, La"),
        SpanishProvince("27", "Lugo"),
        SpanishProvince("28", "Madrid"),
        SpanishProvince("29", "Málaga"),
        SpanishProvince("30", "Murcia"),
        SpanishProvince("31", "Navarra", aliases: ["Nafarroa"]),
        SpanishProvince("32", "Ourense", aliases: ["Orense"]),
        SpanishProvince("33", "Asturias"),
        SpanishProvince("34", "Palencia"),
        SpanishProvince("35", "Las Palmas", official: "Palmas, Las", aliases: ["Gran Canaria", "Lanzarote", "Fuerteventura"]),
        SpanishProvince("36", "Pontevedra"),
        SpanishProvince("37", "Salamanca"),
        SpanishProvince("38", "Santa Cruz de Tenerife"),
        SpanishProvince("39", "Cantabria"),
        SpanishProvince("40", "Segovia"),
        SpanishProvince("41", "Sevilla"),
        SpanishProvince("42", "Soria"),
        SpanishProvince("43", "Tarragona"),
        SpanishProvince("44", "Teruel"),
        SpanishProvince("45", "Toledo"),
        SpanishProvince("46", "Valencia", official: "Valencia/València"),
        SpanishProvince("47", "Valladolid"),
        SpanishProvince("48", "Bizkaia", aliases: ["Vizcaya"]),
        SpanishProvince("49", "Zamora"),
        SpanishProvince("50", "Zaragoza"),
        SpanishProvince("51", "Ceuta"),
        SpanishProvince("52", "Melilla"),
    ]

    /// Provinces with a name that contains `text`, ignoring case and accents.
    static func matching(_ text: String) -> [SpanishProvince] {
        let query = text.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !query.isEmpty else { return all }
        return all.filter { province in
            province.allNames.contains {
                $0.range(of: query, options: [.caseInsensitive, .diacriticInsensitive]) != nil
            }
        }
    }
}
