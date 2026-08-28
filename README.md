# h42n42

Client-side OCaml game (Eliom / Js_of_ocaml). Creets wander between a toxic
river and a hospital. Keep the population healthy as long as you can.

## Prerequisites

- Docker
- Docker Compose

## Setup and run

From this directory:

```sh
docker compose up --build
```

(The subject writes `docker-compose up --build`; either form is fine on current Docker Desktop.)

Open http://localhost:8080

Stop with Ctrl+C.

## Rules

- Green creets are healthy. They bounce in the grey arena.
- The blue band at the top is the river: touch it and the creet becomes sick (purple, 15% slower).
- Drag with the mouse. While held, a creet cannot be infected.
- Drop a sick creet on the green hospital band to heal it. Walking in does not heal.
- Sick creets infect healthy ones on contact (2% per tick while overlapping).
- About every 10s, a sick creet may become berserk (red, grows, then dies) or mean (orange, chases healthy, dies after 60s). Those cannot be dragged or healed.
- Speed increases over time. New creets spawn every 5s while any healthy one lives.
- GAME OVER when no healthy creets remain.

## Bonuses

None.

## Build (inside the container)

`make all`, `make clean`, `make fclean`, `make re`.
The Docker image already runs `make all` then `make test.byte` on port 8080.
