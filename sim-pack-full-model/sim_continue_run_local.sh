#!/bin/sh

export RUN_MODE=local

SIM_TIMEOUT=3600   # seconds; a sim exceeding this is killed and retried next pass
MAX_PASSES=5

run_one_sim() {
    java -cp app/netlogo-6.4.0.jar:. -Dnetlogo.extensions.dir=. ModelSim &
    sim_pid=$!
    ( sleep "$SIM_TIMEOUT"; kill -9 "$sim_pid" 2>/dev/null ) &
    killer_pid=$!
    wait "$sim_pid" 2>/dev/null
    kill -9 "$killer_pid" 2>/dev/null
    wait "$killer_pid" 2>/dev/null
}

javac -cp app/netlogo-6.4.0.jar ModelSim.java   # ensure the driver is built
Rscript check_missing.R                          # build the queue from current gaps

if [ ! -f "gen_sim_params.csv" ]; then
    echo ">>> Nothing missing - all sims already complete."
else
    pass=0
    while : ; do
        pass=$((pass + 1))
        echo ">>> Continue pass $pass"
        while [ -f "gen_sim_params.csv" ]; do
            Rscript sim_track.R
            Rscript generate_agent_mfs.R
            run_one_sim
        done
        Rscript check_missing.R
        [ ! -f "gen_sim_params.csv" ] && { echo ">>> All sims complete."; break; }
        [ "$pass" -ge "$MAX_PASSES" ] && { echo ">>> Reached MAX_PASSES; sims still incomplete."; break; }
    done
fi

csvstack ./outputs/raw_csv/*.csv > ./outputs/combined_data/Turtle_data_raw.csv
