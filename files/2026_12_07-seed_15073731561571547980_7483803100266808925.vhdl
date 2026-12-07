-- Seed: 15073731561571547980,7483803100266808925

entity qwfzanfu is
  port (xiwxqcnj : inout boolean_vector(3 to 1));
end qwfzanfu;

architecture xyockpvtos of qwfzanfu is
  
begin
  
end xyockpvtos;

entity ep is
  port (o : out real; dtjtjvxuv : in time);
end ep;

architecture dddmninahw of ep is
  signal kbzdmhucmy : boolean_vector(3 to 1);
  signal bxawnu : boolean_vector(3 to 1);
  signal phfx : boolean_vector(3 to 1);
  signal jlkkv : boolean_vector(3 to 1);
begin
  fkbkxiqn : entity work.qwfzanfu
    port map (xiwxqcnj => jlkkv);
  aruvlnjdd : entity work.qwfzanfu
    port map (xiwxqcnj => phfx);
  ctgsoh : entity work.qwfzanfu
    port map (xiwxqcnj => bxawnu);
  bunykhzf : entity work.qwfzanfu
    port map (xiwxqcnj => kbzdmhucmy);
  
  -- Single-driven assignments
  o <= o;
end dddmninahw;



-- Seed after: 12138881931010560333,7483803100266808925
