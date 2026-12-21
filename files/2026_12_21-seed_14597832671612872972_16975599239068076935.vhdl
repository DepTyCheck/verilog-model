-- Seed: 14597832671612872972,16975599239068076935

entity tvzaystvlo is
  port (enxclzixt : linkage time);
end tvzaystvlo;

architecture flylspc of tvzaystvlo is
  
begin
  
end flylspc;

entity lvnktizjgh is
  port (tsy : in time; rxxuoenq : buffer integer; frbmkdmh : buffer integer_vector(4 to 3));
end lvnktizjgh;

architecture pzy of lvnktizjgh is
  signal ymkkqk : time;
  signal zfvrq : time;
  signal pjqpccreh : time;
  signal hiqykr : time;
begin
  nnvaryt : entity work.tvzaystvlo
    port map (enxclzixt => hiqykr);
  zvyllrnt : entity work.tvzaystvlo
    port map (enxclzixt => pjqpccreh);
  vtcdcljv : entity work.tvzaystvlo
    port map (enxclzixt => zfvrq);
  nrty : entity work.tvzaystvlo
    port map (enxclzixt => ymkkqk);
  
  -- Single-driven assignments
  frbmkdmh <= (others => 0);
end pzy;



-- Seed after: 8599425051271053266,16975599239068076935
