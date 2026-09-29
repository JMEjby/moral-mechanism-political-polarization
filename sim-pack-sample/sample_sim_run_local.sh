#!/bin/sh
SIM_TIMEOUT=1200   # seconds; a sim exceeding this is killed and retried next pass
MAX_PASSES=10      # stop retrying after this many passes even if gaps remain

run_one_sim() {
    java -cp app/netlogo-6.4.0.jar:. -Dnetlogo.extensions.dir=. ModelSim &
    sim_pid=$!
    ( sleep "$SIM_TIMEOUT"; kill -9 "$sim_pid" 2>/dev/null ) &
    killer_pid=$!
    wait "$sim_pid" 2>/dev/null
    kill -9 "$killer_pid" 2>/dev/null
    wait "$killer_pid" 2>/dev/null
}

Rscript generate_sample_params.R
javac -cp app/netlogo-6.4.0.jar ModelSim.java

pass=0
while : ; do
    pass=$((pass + 1))
    echo ">>> Simulation pass $pass"
    while [ -f "gen_sim_params.csv" ]; do
        Rscript sim_track.R
        Rscript generate_agent_mfs.R
        run_one_sim
    done
    Rscript check_missing.R
    if [ ! -f "gen_sim_params.csv" ]; then
        echo ">>> All sims complete after $pass pass(es)."; break
    fi
    if [ "$pass" -ge "$MAX_PASSES" ]; then
        echo ">>> Reached MAX_PASSES ($MAX_PASSES) with sims still incomplete (see above)."; break
    fi
    echo ">>> Some sims incomplete - re-running them..."
done

csvstack ./outputs/raw_csv/*.csv > ./outputs/combined_data/Turtle_data_raw.csv
