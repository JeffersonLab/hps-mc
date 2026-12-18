#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdhep_util.hh>

#include <unistd.h>

/**
 * Appends the generator-level (LHE) outgoing particles to each event of a StdHep file as
 * documentation entries (isthep = 3), so the exact MadGraph kinematics travel with the event.
 *
 * The LHE -> StdHep converters (EGS5) transport the particles through the target before writing
 * them, so the status-1 particles no longer carry the generated momenta. Quantities defined at
 * generation, e.g. the pair mass used to slice a sample, must be recomputed from these copies.
 *
 * Each copy has the LHE PDG ID and four-momentum, no daughters, one root mother of the simulated
 * particles as its only mother (one full set per root, so it stays in whichever particle tree the
 * HPS readout keeps), and the vertex of
 * the first status-1 particle of the event. The heavy target (|PDG| = 9000002 by default) and
 * incoming particles are skipped. StdHep and LHE events are matched in order; the tool fails if
 * their numbers differ.
 */
static bool next_lhe_event(FILE *in, vector<stdhep_entry> *out, int target_id)
{
  char line[1000];
  bool found = false;
  while (fgets(line, sizeof(line), in) != NULL) {
    if (strstr(line, "<event") != NULL) {
      found = true;
      break;
    }
  }
  if (!found) return false;

  int nup = 0;
  if (fgets(line, sizeof(line), in) == NULL || sscanf(line, "%d", &nup) != 1) return false;
  for (int i = 0; i < nup; i++) {
    if (fgets(line, sizeof(line), in) == NULL) return false;
    stdhep_entry e;
    int istup, mo1, mo2;
    if (sscanf(line, "%d %d %d %d %*d %*d %lf %lf %lf %lf %lf",
               &e.idhep, &istup, &mo1, &mo2,
               &e.phep[0], &e.phep[1], &e.phep[2], &e.phep[3], &e.phep[4]) != 9) return false;
    if (istup != 1 || abs(e.idhep) == target_id) continue;
    e.isthep = 3;  //!< documentation particle, not simulated
    e.jmohep[0] = e.jmohep[1] = 0;
    e.jdahep[0] = e.jdahep[1] = 0;
    for (int j = 0; j < 4; j++) e.vhep[j] = 0.0;
    out->push_back(e);
  }
  return true;
}

int main(int argc, char **argv)
{
  int target_id = 9000002;
  int c;
  while ((c = getopt(argc, argv, "ht:")) != -1)
    switch (c) {
      case 'h':
        printf("usage: add_lhe_truth [-t target_pdg] <input stdhep> <input lhe> <output stdhep>\n");
        printf("-t: |PDG ID| of the heavy target to skip (default 9000002)\n");
        return 0;
      case 't':
        target_id = atoi(optarg);
        break;
      default:
        printf("Invalid option or missing option argument; -h to list options\n");
        return 1;
    }

  if (argc - optind < 3) {
    printf("usage: add_lhe_truth [-t target_pdg] <input stdhep> <input lhe> <output stdhep>\n");
    return 1;
  }

  int istream = 0;
  int ostream = 1;
  int n_events = open_read(argv[optind], istream);
  FILE *lhe = fopen(argv[optind + 1], "r");
  if (lhe == NULL) {
    fprintf(stderr, "add_lhe_truth: cannot open LHE file %s\n", argv[optind + 1]);
    return 1;
  }
  open_write(argv[optind + 2], ostream, n_events);

  vector<stdhep_entry> event;
  vector<stdhep_entry> truth;
  long n = 0;
  while (read_next(istream)) {
    int nevhep = read_stdhep(&event);
    truth.clear();
    if (!next_lhe_event(lhe, &truth, target_id)) {
      fprintf(stderr, "add_lhe_truth: LHE file has fewer events than the StdHep file (%ld)\n", n);
      return 2;
    }
    // Roots of the simulated particles: follow the first mother up from every status-1 entry. The
    // HPS readout keeps only the particle trees (root and all descendants) of particles that made
    // hits, so a parentless copy is dropped, and a copy with two mothers breaks the output when only
    // one of the two trees is kept (dangling parent). So every root gets its own complete set of
    // copies, each copy with that root as its only mother. RAD from AddMotherFullTruth has two roots
    // (623 recoil, 622 pair) and gets two identical sets; whichever tree is read out carries one.
    double vtx[4] = {0.0, 0.0, 0.0, 0.0};
    vector<int> roots;  // 1-based StdHep indices
    bool have_vtx = false;
    for (size_t i = 0; i < event.size(); i++) {
      if (event[i].isthep != 1) continue;
      if (!have_vtx) {
        for (int j = 0; j < 4; j++) vtx[j] = event[i].vhep[j];
        have_vtx = true;
      }
      int r = (int) i + 1;
      for (int guard = 0; guard < 100 && event[r - 1].jmohep[0] > 0; guard++) r = event[r - 1].jmohep[0];
      if (r == (int) i + 1) continue;  // no mother: not part of a documented tree
      bool seen = false;
      for (size_t k = 0; k < roots.size(); k++) seen = seen || roots[k] == r;
      if (!seen) roots.push_back(r);
    }
    if (roots.empty()) roots.push_back(0);  // no documented tree: one parentless set
    for (size_t k = 0; k < roots.size(); k++) {
      int r = roots[k];
      int first = (int) event.size() + 1;
      for (size_t i = 0; i < truth.size(); i++) {
        stdhep_entry e = truth[i];
        for (int j = 0; j < 4; j++) e.vhep[j] = vtx[j];
        e.jmohep[0] = e.jmohep[1] = r;
        event.push_back(e);
      }
      // Point the root's daughter range at its copies too: extend it when they directly follow its
      // daughters, or set it when the root had none.
      if (r > 0 && !truth.empty()) {
        stdhep_entry &m = event[r - 1];
        if (m.jdahep[0] == 0) {
          m.jdahep[0] = first;
          m.jdahep[1] = (int) event.size();
        } else if (m.jdahep[1] == first - 1) {
          m.jdahep[1] = (int) event.size();
        }
      }
    }
    write_stdhep(&event, nevhep);
    write_file(ostream);
    n++;
  }
  close_read(istream);
  close_write(ostream);

  vector<stdhep_entry> extra;
  if (next_lhe_event(lhe, &extra, target_id)) {
    fprintf(stderr, "add_lhe_truth: LHE file has more events than the StdHep file (%ld)\n", n);
    fclose(lhe);
    return 2;
  }
  fclose(lhe);
  printf("add_lhe_truth: %ld events\n", n);
  return 0;
}
