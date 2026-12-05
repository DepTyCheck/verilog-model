-- Seed: 3906987863344158493,2367547912866441307

entity bl is
  port (sghstjluq : in time);
end bl;

architecture xnvhus of bl is
  
begin
  
end xnvhus;

entity bqaecncz is
  port (icqcvg : buffer boolean);
end bqaecncz;

architecture gl of bqaecncz is
  signal bkzqejov : time;
  signal qyvdg : time;
  signal syatqnt : time;
  signal d : time;
begin
  kfj : entity work.bl
    port map (sghstjluq => d);
  zmxkcp : entity work.bl
    port map (sghstjluq => syatqnt);
  yymw : entity work.bl
    port map (sghstjluq => qyvdg);
  yhk : entity work.bl
    port map (sghstjluq => bkzqejov);
  
  -- Single-driven assignments
  bkzqejov <= 8#6# fs;
  syatqnt <= qyvdg;
end gl;



-- Seed after: 9390002143467042840,2367547912866441307
