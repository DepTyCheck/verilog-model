-- Seed: 18185503667667145675,14900487057628503029

entity uzikk is
  port (itkhyvrtat : buffer time);
end uzikk;

architecture tsk of uzikk is
  
begin
  -- Single-driven assignments
  itkhyvrtat <= 2#011.1_0_0_1# fs;
end tsk;



-- Seed after: 7903326692980659060,14900487057628503029
