#!/bin/sh
# Grid Engine options (lines prefixed with #$)
#$ -N moral_sig_sims
#$ -wd /exports/eddie/scratch/s1917169/moral-mechanism-political-polarization/sim-pack-full-model
#$ -m beas
#$ -M s1917169@ed.ac.uk
#$ -l h_rt=100:00:00
#$ -l h_vmem=50G

. /etc/profile.d/modules.sh
module load R/4.4
module load java/jdk-22.0.1
module load anaconda

if ! command -v csvstack &> /dev/null; then
    echo "csvkit not found. Installing..."
    pip install csvkit
else
    echo "csvkit is already installed."
fi

export RUN_MODE=remote

SIM_TIMEOUT=3600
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

Rscript generate_params.R
cp gen_sim_params_fixed.csv /home/s1917169/moral-mechanism-political-polarization/sim-pack-full-model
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
        echo ">>> Reached MAX_PASSES with sims still incomplete (see above)."; break
    fi
done

csvstack ./outputs/raw_csv/*.csv > ./outputs/combined_data/Turtle_data_raw.csv