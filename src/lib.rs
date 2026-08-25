extern crate proc_macro;
use proc_macro::TokenStream;
use quote::quote;

#[proc_macro_derive(DeltaField, attributes(derive_pest))]
pub fn delta_field_derive(input: TokenStream) -> TokenStream {
    let ast = syn::parse(input).unwrap();
    impl_delta_field(&ast)
}

#[proc_macro_derive(DeltaStruct, attributes(derive_pest))]
pub fn delta_struct_derive(input: TokenStream) -> TokenStream {
    let ast = syn::parse(input).unwrap();
    impl_delta_struct(&ast)
}

#[proc_macro_derive(DeltaFile, attributes(derive_pest))]
pub fn delta_file_derive(input: TokenStream) -> TokenStream {
    let ast = syn::parse(input).unwrap();
    impl_delta_file(&ast)
}

fn impl_delta_field(ast: &syn::DeriveInput) -> TokenStream {
    let name = &ast.ident;
    let rule_variant = match parse_rule_variant(ast) {
        Ok(rule_variant) => rule_variant,
        Err(err) => return err.to_compile_error().into(),
    };

    let variants = match &ast.data {
        syn::Data::Enum(data) => data
            .variants
            .iter()
            .map(|variant| {
                let variant_name = &variant.ident;

                quote! {
                    stringify!(#variant_name) => Ok(Self::#variant_name),
                }
            })
            .collect::<Vec<_>>(),
        _ => {
            return syn::Error::new_spanned(name, "DeltaField can only be derived for enums")
                .to_compile_error()
                .into();
        }
    };

    let generated = quote! {
        impl DeltaField<Self> for #name {
            fn new(pair: Pair<'_, Rule>) -> DeltaParseResult<Self> {
                pair_check!(pair, Rule::#rule_variant);

                match pair.first_inner_to_str()? {
                    #(#variants)*
                    s => Err(DeltaParserError::ParseError(format!("Unknown {} type: {s}", stringify!(#name)))),
                }
            }
        }
    };

    generated.into()
}

fn impl_delta_struct(ast: &syn::DeriveInput) -> TokenStream {
    let name = &ast.ident;
    let rule_variant = match parse_rule_variant(ast) {
        Ok(rule_variant) => rule_variant,
        Err(err) => return err.to_compile_error().into(),
    };

    let fields = match &ast.data {
        syn::Data::Struct(data) => match &data.fields {
            syn::Fields::Named(fields) => &fields.named,
            _ => {
                return syn::Error::new_spanned(
                    name,
                    "DeltaStruct requires a struct with named fields",
                )
                .to_compile_error()
                .into();
            }
        },
        _ => {
            return syn::Error::new_spanned(name, "DeltaStruct can only be derived for structs")
                .to_compile_error()
                .into();
        }
    };

    let mut declarations = Vec::new();
    let mut match_arms = Vec::new();
    let mut build_fields = Vec::new();

    for field in fields {
        let Some(field_name) = &field.ident else {
            return syn::Error::new_spanned(field, "DeltaStruct requires named fields")
                .to_compile_error()
                .into();
        };
        let field_ty = &field.ty;

        if let Some(inner_ty) = extract_vec_inner_type(field_ty) {
            // Check if the field is a Vec<T>
            let Some(rule_ident) = type_last_ident(inner_ty) else {
                return syn::Error::new_spanned(
                    inner_ty,
                    "cannot infer Rule variant for Vec field item type",
                )
                .to_compile_error()
                .into();
            };

            declarations.push(quote! {
                let mut #field_name: #field_ty = vec![];
            });
            match_arms.push(quote! {
                Rule::#rule_ident => {
                    #field_name.push(<#inner_ty>::new(in_pa)?);
                }
            });
            build_fields.push(quote! {
                #field_name
            });
        } else if let Some(inner_ty) = extract_option_inner_type(field_ty) {
            // Check if the field is an Option<T>
            let Some(rule_ident) = type_last_ident(inner_ty) else {
                return syn::Error::new_spanned(
                    inner_ty,
                    "cannot infer Rule variant for Option field item type",
                )
                .to_compile_error()
                .into();
            };

            declarations.push(quote! {
                let mut #field_name = None;
            });

            if is_string_type(inner_ty) {
                match_arms.push(quote! {
                    Rule::#field_name => {
                        #field_name = Some(in_pa.first_inner_to_str()?.into());
                    }
                });
            } else if is_i32_type(inner_ty) {
                match_arms.push(quote! {
                    Rule::#field_name => {
                        #field_name = Some(in_pa.first_inner_to_num()?.into());
                    }
                });
            } else if is_bool_type(inner_ty) {
                match_arms.push(quote! {
                    Rule::#field_name => {
                        #field_name = Some(in_pa.first_inner_to_bool()?);
                    }
                });
            } else {
                match_arms.push(quote! {
                    Rule::#field_name => {
                        #field_name = Some(<#inner_ty>::new(in_pa)?);
                    }
                });
            }

            build_fields.push(quote! {
                #field_name
            });
        } else if is_string_type(field_ty) {
            // Check if the field is a String
            declarations.push(quote! {
                let mut #field_name: Option<#field_ty> = None;
            });
            match_arms.push(quote! {
                Rule::#field_name => {
                    #field_name = Some(in_pa.first_inner_to_str()?.into());
                }
            });
            build_fields.push(quote! {
                #field_name: #field_name.ok_or_else(|| {
                    DeltaParserError::ParseError(format!(
                        "Missing field `{}` in {}",
                        stringify!(#field_name),
                        stringify!(#name)
                    ))
                })?
            });
        } else {
            // Captures other types that implement fn new(pair: Pair<'_, Rule>)
            declarations.push(quote! {
                let mut #field_name: Option<#field_ty> = None;
            });
            match_arms.push(quote! {
                Rule::#field_name => {
                    #field_name = Some(<#field_ty>::new(in_pa)?);
                }
            });
            build_fields.push(quote! {
                #field_name: #field_name.ok_or_else(|| {
                    DeltaParserError::ParseError(format!(
                        "Missing field `{}` in {}",
                        stringify!(#field_name),
                        stringify!(#name)
                    ))
                })?
            });
        }
    }

    let generated = quote! {
        impl DeltaStruct<Self> for #name {
            fn from_str(s: &str) -> DeltaParseResult<Self> {
                let pair = parse_to_pair(s, Rule::#rule_variant)?;
                Self::new(pair)
            }

            fn new(pair: Pair<'_, Rule>) -> DeltaParseResult<Self> {
                pair_check!(pair, Rule::#rule_variant);

                #(#declarations)*

                for in_pa in pair.into_inner() {
                    match in_pa.as_rule() {
                        #(#match_arms)*
                        s => Err(DeltaParserError::ParseError(format!(
                            "Unexpected rule in {}: {s:?}",
                            stringify!(#name)
                        )))?,
                    }
                }

                Ok(Self { #(#build_fields),* })
            }
        }
    };

    generated.into()
}

fn impl_delta_file(ast: &syn::DeriveInput) -> TokenStream {
    let name = &ast.ident;
    let rule_variant = match parse_rule_variant(ast) {
        Ok(rule_variant) => rule_variant,
        Err(err) => return err.to_compile_error().into(),
    };

    let fields = match &ast.data {
        syn::Data::Struct(data) => match &data.fields {
            syn::Fields::Named(fields) => &fields.named,
            _ => {
                return syn::Error::new_spanned(
                    name,
                    "DeltaStruct requires a struct with named fields",
                )
                .to_compile_error()
                .into();
            }
        },
        _ => {
            return syn::Error::new_spanned(name, "DeltaStruct can only be derived for structs")
                .to_compile_error()
                .into();
        }
    };

    let mut declarations = Vec::new();
    let mut match_arms = Vec::new();
    let mut build_fields = Vec::new();

    for field in fields {
        let Some(field_name) = &field.ident else {
            return syn::Error::new_spanned(field, "DeltaStruct requires named fields")
                .to_compile_error()
                .into();
        };
        let field_ty = &field.ty;

        if let Some(inner_ty) = extract_vec_inner_type(field_ty) {
            // Check if the field is a Vec<T>
            let Some(rule_ident) = type_last_ident(inner_ty) else {
                return syn::Error::new_spanned(
                    inner_ty,
                    "cannot infer Rule variant for Vec field item type",
                )
                .to_compile_error()
                .into();
            };

            declarations.push(quote! {
                let mut #field_name: #field_ty = vec![];
            });
            match_arms.push(quote! {
                Rule::#rule_ident => {
                    #field_name.push(<#inner_ty>::new(pair)?);
                }
            });
            build_fields.push(quote! {
                #field_name
            });
        } else if is_string_type(field_ty) {
            // Check if the field is a String
            declarations.push(quote! {
                let mut #field_name: Option<#field_ty> = None;
            });
            match_arms.push(quote! {
                Rule::#field_name => {
                    #field_name = Some(pair.as_str().into());
                }
            });
            build_fields.push(quote! {
                #field_name: #field_name.ok_or_else(|| {
                    DeltaParserError::ParseError(format!(
                        "Missing field `{}` in {}",
                        stringify!(#field_name),
                        stringify!(#name)
                    ))
                })?
            });
        } else {
            // Captures other types that implement fn new(pair: Pair<'_, Rule>)
            declarations.push(quote! {
                let mut #field_name: Option<#field_ty> = None;
            });
            match_arms.push(quote! {
                Rule::#field_name => {
                    #field_name = Some(<#field_ty>::new(pair)?);
                }
            });
            build_fields.push(quote! {
                #field_name: #field_name.ok_or_else(|| {
                    DeltaParserError::ParseError(format!(
                        "Missing field `{}` in {}",
                        stringify!(#field_name),
                        stringify!(#name)
                    ))
                })?
            });
        }
    }

    let generated = quote! {
        impl DeltaFile<Self> for #name {
            fn from_str(s: &str) -> DeltaParseResult<Self> {
                let pairs = parse_to_pairs(s, Rule::#rule_variant)?;
                Self::new(pairs)
            }

            fn new(pairs: Pairs<'_, Rule>) -> DeltaParseResult<Self> {
                #(#declarations)*

                for pair in pairs {
                    match pair.as_rule() {
                        #(#match_arms)*
                        s => Err(DeltaParserError::ParseError(format!(
                            "Unexpected rule in {}: {s:?}",
                            stringify!(#name)
                        )))?,
                    }
                }

                Ok(Self { #(#build_fields),* })
            }
        }
    };

    generated.into()
}

fn parse_rule_variant(ast: &syn::DeriveInput) -> Result<syn::Ident, syn::Error> {
    let mut rule_variant = ast.ident.clone();

    for attr in &ast.attrs {
        if !attr.path().is_ident("derive_pest") {
            continue;
        }

        attr.parse_nested_meta(|meta| {
            if meta.path.is_ident("rule") {
                let value = meta.value()?;
                let ident: syn::Ident = value.parse()?;
                rule_variant = ident;
                Ok(())
            } else {
                Err(meta.error("unsupported derive_pest option; expected `rule = SomeVariant`"))
            }
        })?;
    }

    Ok(rule_variant)
}

fn is_string_type(ty: &syn::Type) -> bool {
    match ty {
        syn::Type::Path(type_path) => type_path
            .path
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "String"),
        _ => false,
    }
}

fn is_i32_type(ty: &syn::Type) -> bool {
    match ty {
        syn::Type::Path(type_path) => type_path
            .path
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "i32"),
        _ => false,
    }
}

fn is_bool_type(ty: &syn::Type) -> bool {
    match ty {
        syn::Type::Path(type_path) => type_path
            .path
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "bool"),
        _ => false,
    }
}

fn extract_vec_inner_type(ty: &syn::Type) -> Option<&syn::Type> {
    let syn::Type::Path(type_path) = ty else {
        return None;
    };
    let seg = type_path.path.segments.last()?;
    if seg.ident != "Vec" {
        return None;
    }

    let syn::PathArguments::AngleBracketed(args) = &seg.arguments else {
        return None;
    };

    args.args.iter().find_map(|arg| {
        if let syn::GenericArgument::Type(inner_ty) = arg {
            Some(inner_ty)
        } else {
            None
        }
    })
}

fn extract_option_inner_type(ty: &syn::Type) -> Option<&syn::Type> {
    let syn::Type::Path(type_path) = ty else {
        return None;
    };
    let seg = type_path.path.segments.last()?;
    if seg.ident != "Option" {
        return None;
    }

    let syn::PathArguments::AngleBracketed(args) = &seg.arguments else {
        return None;
    };

    args.args.iter().find_map(|arg| {
        if let syn::GenericArgument::Type(inner_ty) = arg {
            Some(inner_ty)
        } else {
            None
        }
    })
}

fn type_last_ident(ty: &syn::Type) -> Option<syn::Ident> {
    match ty {
        syn::Type::Path(type_path) => type_path.path.segments.last().map(|seg| seg.ident.clone()),
        _ => None,
    }
}
