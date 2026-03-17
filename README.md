# Social Network Simulation

A concurrent Haskell application simulating a social network using threads and MVars.

## Prerequisites
- [Haskell Stack](https://docs.haskellstack.org/en/stable/README/)

## Running the Simulation

1.  **Build**:
    ```bash
    stack build
    ```

2.  **Run**:
    ```bash
    stack run
    ```

3.  **Generate Documentation**:
    ```bash
    stack haddock
    ```

## Features (MSc Level)
- **Dynamic Network Topology**: Users follow/unfollow based on influence (Preferential Attachment).
- **Agent Personalities**:
    -   **Influencer**: High visibility, drives trends.
    -   **Spammer**: High frequency, low quality.
    -   **Lurker**: Passive consumer.
    -   **Normal**: Baseline behavior.
- **Multicast Messaging**: Simulates a "Feed" architecture (posts go to followers).
- **Real-time Analytics**: Trending topics and influence leaderboards.
