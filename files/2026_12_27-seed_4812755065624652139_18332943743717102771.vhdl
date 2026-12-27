-- Seed: 4812755065624652139,18332943743717102771

entity huioxibif is
  port (uq : in time);
end huioxibif;

architecture wp of huioxibif is
  
begin
  
end wp;

entity xi is
  port (pqyvupdksq : inout severity_level; aw : buffer time);
end xi;

architecture wrnwsq of xi is
  signal tihurprzsw : time;
  signal zmmx : time;
begin
  gvofyb : entity work.huioxibif
    port map (uq => aw);
  bqggkjrx : entity work.huioxibif
    port map (uq => zmmx);
  ids : entity work.huioxibif
    port map (uq => tihurprzsw);
  
  -- Single-driven assignments
  zmmx <= aw;
  aw <= aw;
end wrnwsq;



-- Seed after: 9986328809284982209,18332943743717102771
