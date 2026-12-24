import UIKit
import Capacitor
import WebKit

class SceneDelegate: UIResponder, UIWindowSceneDelegate {
    var window: UIWindow?

    private weak var bridgeController: CAPBridgeViewController?
    private var routeObserver: NSObjectProtocol?
    private var loadingObservation: NSKeyValueObservation?

    deinit {
        if let routeObserver { NotificationCenter.default.removeObserver(routeObserver) }
    }

    func scene(_ scene: UIScene, willConnectTo session: UISceneSession, options connectionOptions: UIScene.ConnectionOptions) {
        guard let windowScene = scene as? UIWindowScene else { return }

        let controller = CAPBridgeViewController()
        window = UIWindow(windowScene: windowScene)
        window?.rootViewController = controller
        window?.makeKeyAndVisible()
        bridgeController = controller

        SceneDelegateProxy.shared.scene(scene, willConnectTo: session, options: connectionOptions)

        observeRoutes()
        connectionOptions.userActivities.forEach(requestRoute)
        openPendingRoute() // an intent can run before the scene connects
    }

    func sceneDidBecomeActive(_ scene: UIScene) {
        openPendingRoute()
    }

    func scene(_ scene: UIScene, openURLContexts URLContexts: Set<UIOpenURLContext>) {
        SceneDelegateProxy.shared.scene(scene, openURLContexts: URLContexts)
    }

    func scene(_ scene: UIScene, continue userActivity: NSUserActivity) {
        requestRoute(from: userActivity)
        SceneDelegateProxy.shared.scene(scene, continue: userActivity)
    }

    // MARK: - Routes from Spotlight, Siri and Shortcuts

    private func requestRoute(from activity: NSUserActivity) {
        guard let route = SpotlightIndexer.route(from: activity) else { return }
        PendingRoute.shared.request(route)
    }

    private func observeRoutes() {
        routeObserver = NotificationCenter.default.addObserver(forName: .mapaNavigateRoute, object: nil, queue: .main) { [weak self] _ in
            MainActor.assumeIsolated { self?.openPendingRoute() }
        }
        // On a cold start the page is still loading: a route set now would be lost with the old document.
        loadingObservation = bridgeController?.webView?.observe(\.isLoading) { [weak self] _, _ in
            DispatchQueue.main.async { self?.openPendingRoute() }
        }
    }

    /// Gives the pending route to the web app. If it cannot be delivered, it stays pending.
    /// The web app reads `__pendingMapaRoute` when it finishes booting, and listens to `mapa:route` after that.
    private func openPendingRoute() {
        guard let route = PendingRoute.shared.route,
              let webView = bridgeController?.webView,
              webView.url != nil, !webView.isLoading else { return }
        PendingRoute.shared.clear()
        // PendingRoute only accepts known routes, so the value needs no escaping.
        let script = """
        window.__pendingMapaRoute = '\(route)';
        window.dispatchEvent(new CustomEvent('mapa:route', { detail: '\(route)' }));
        true;
        """
        webView.evaluateJavaScript(script) { _, error in
            // The web process can be gone after a long time in the background: keep the route for the reload.
            if error != nil, PendingRoute.shared.route == nil { PendingRoute.shared.restore(route) }
        }
    }
}
