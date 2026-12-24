-- Seed: 9216470957750321995,2091696136730620127

entity bngmx is
  port (tpbkp : in time; dauh : inout time);
end bngmx;

architecture cxt of bngmx is
  
begin
  -- Single-driven assignments
  dauh <= 1 min;
end cxt;

entity mg is
  port (tjvj : linkage integer_vector(4 to 4); epi : linkage real);
end mg;

architecture uhwi of mg is
  signal lhkll : time;
  signal ess : time;
  signal lmmxewwj : time;
  signal vipohusen : time;
begin
  e : entity work.bngmx
    port map (tpbkp => vipohusen, dauh => lmmxewwj);
  axdnby : entity work.bngmx
    port map (tpbkp => ess, dauh => vipohusen);
  zikvtg : entity work.bngmx
    port map (tpbkp => lmmxewwj, dauh => ess);
  prqvdlce : entity work.bngmx
    port map (tpbkp => lhkll, dauh => lhkll);
end uhwi;



-- Seed after: 15899719564948399048,2091696136730620127
