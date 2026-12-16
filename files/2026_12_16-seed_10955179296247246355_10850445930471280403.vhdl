-- Seed: 10955179296247246355,10850445930471280403

entity nabaoybn is
  port (ox : buffer time_vector(1 to 4); orvheox : in boolean; xvjgub : linkage time; dsuhpyrmix : inout bit);
end nabaoybn;

architecture uqlm of nabaoybn is
  
begin
  
end uqlm;

entity dnvho is
  port (lvjch : out real);
end dnvho;

architecture gvhbdho of dnvho is
  signal zmfhrlekw : bit;
  signal vwhyzyfhjc : time;
  signal ftbgigy : time_vector(1 to 4);
  signal ruqhy : bit;
  signal zehbojjzxs : time;
  signal acv : boolean;
  signal inxogbcg : time_vector(1 to 4);
  signal grhyiwqd : bit;
  signal ukjlrkpt : time;
  signal tzebi : boolean;
  signal tfn : time_vector(1 to 4);
begin
  p : entity work.nabaoybn
    port map (ox => tfn, orvheox => tzebi, xvjgub => ukjlrkpt, dsuhpyrmix => grhyiwqd);
  otnq : entity work.nabaoybn
    port map (ox => inxogbcg, orvheox => acv, xvjgub => zehbojjzxs, dsuhpyrmix => ruqhy);
  mvdo : entity work.nabaoybn
    port map (ox => ftbgigy, orvheox => tzebi, xvjgub => vwhyzyfhjc, dsuhpyrmix => zmfhrlekw);
  
  -- Single-driven assignments
  lvjch <= lvjch;
  tzebi <= tzebi;
end gvhbdho;



-- Seed after: 2596630403596186726,10850445930471280403
