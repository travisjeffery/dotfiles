use std::process::ExitCode;

use chrome_cdp_relay::cli::{parse_args, usage, ParseOutcome};
use chrome_cdp_relay::relay::start_relay;
use tokio::sync::watch;

async fn wait_for_shutdown_signal() {
    #[cfg(unix)]
    {
        use tokio::signal::unix::{signal, SignalKind};
        let mut sigterm = signal(SignalKind::terminate()).ok();
        let mut sigint = signal(SignalKind::interrupt()).ok();
        tokio::select! {
            _ = async {
                if let Some(ref mut s) = sigterm {
                    s.recv().await;
                } else {
                    std::future::pending::<()>().await;
                }
            } => {}
            _ = async {
                if let Some(ref mut s) = sigint {
                    s.recv().await;
                } else {
                    std::future::pending::<()>().await;
                }
            } => {}
        }
    }
    #[cfg(not(unix))]
    {
        let _ = tokio::signal::ctrl_c().await;
    }
}

#[tokio::main]
async fn main() -> ExitCode {
    let cfg = match parse_args(std::env::args()) {
        Ok(ParseOutcome::Run(cfg)) => *cfg,
        Ok(ParseOutcome::Help) => {
            print!("{}", usage());
            return ExitCode::SUCCESS;
        }
        Ok(ParseOutcome::Version) => {
            println!("chrome-cdp-relay {}", env!("CARGO_PKG_VERSION"));
            return ExitCode::SUCCESS;
        }
        Err(err) => {
            eprintln!("error: {err}\n\n{}", usage());
            return ExitCode::from(2);
        }
    };

    let (shutdown_tx, shutdown_rx) = watch::channel(false);

    let running = match start_relay(cfg, shutdown_rx).await {
        Ok(r) => r,
        Err(err) => {
            eprintln!("chrome-cdp-relay: {err}");
            return ExitCode::from(1);
        }
    };

    eprintln!(
        "chrome-cdp-relay: listening on {} (upstream {}, token_required={})",
        running.bound_addr, running.state.upstream_ws_url, running.state.token_required
    );

    tokio::spawn(async move {
        wait_for_shutdown_signal().await;
        let _ = shutdown_tx.send(true);
    });

    match running.handle.await {
        Ok(Ok(())) => ExitCode::SUCCESS,
        Ok(Err(err)) => {
            eprintln!("chrome-cdp-relay: {err}");
            ExitCode::from(1)
        }
        Err(join_err) => {
            eprintln!("chrome-cdp-relay: internal task error: {join_err}");
            ExitCode::from(1)
        }
    }
}
