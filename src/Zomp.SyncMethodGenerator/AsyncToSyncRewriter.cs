using static Microsoft.CodeAnalysis.CSharp.SyntaxFactory;

namespace Zomp.SyncMethodGenerator;

/// <summary>
/// Rewrites a method synchronously.
/// </summary>
/// <remarks>
/// Creates a new instance of <see cref="AsyncToSyncRewriter"/>.
/// </remarks>
/// <param name="semanticModel">The semantic model.</param>
/// <param name="disableNullable">Instructs the source generator that nullable context should be disabled.</param>
/// <param name="preserveProgress">Instructs the source generator to preserve <see cref="IProgress{T}"/> parameters.</param>
/// <param name="preserveCancellationToken">Instructs the source generator to preserve <see cref="CancellationToken"/> parameters.</param>
/// <param name="targetMethod">The method declaration to rewrite; other method declarations are ignored.</param>
internal sealed class AsyncToSyncRewriter(SemanticModel semanticModel, bool disableNullable, bool preserveProgress, bool preserveCancellationToken, MethodDeclarationSyntax targetMethod) : CloningRewriter(semanticModel, targetMethod)
{
    public const string SyncOnly = "SYNC_ONLY";

    // Namespace parts
    private const string Collections = "Collections";
    private const string Func = "Func";
    private const string Generic = "Generic";
    private const string System = "System";
    private const string Tasks = "Tasks";
    private const string Threading = "Threading";

    // Type names
    private const string Memory = nameof(Memory<>);
    private const string IAsyncResult = nameof(global::System.IAsyncResult);
    private const string Object = "object";
    private const string TaskName = nameof(Task);
    private const string TimeProviderTaskExtensions = "TimeProviderTaskExtensions";

    // Members
    private const string CompletedTask = nameof(Task.CompletedTask);
    private const string ConfigureAwait = nameof(Task.ConfigureAwait);
    private const string Delay = nameof(Task<>.Delay);
    private const string FromResult = nameof(Task<>.FromResult);
    private const string WaitAsync = "WaitAsync";
    private const string WhenAll = nameof(Task.WhenAll);
    private const string WhenAny = nameof(Task.WhenAny);
    private const string IsCancellationRequested = nameof(CancellationToken.IsCancellationRequested);
    private const string MoveNextAsync = nameof(IAsyncEnumerator<>.MoveNextAsync);
    private const string DisposeAsync = nameof(IAsyncEnumerator<>.DisposeAsync);
    private const string Span = nameof(Memory<>.Span);

    private const string SystemFunc = $"{System}.{Func}";
    private const string IEnumerable = $"{System}.{Collections}.{Generic}.{nameof(IEnumerable<>)}";
    private const string IEnumerator = $"{System}.{Collections}.{Generic}.{nameof(IEnumerator<>)}";
    private const string TaskFullyQualified = $"{System}.{Threading}.{Tasks}.{TaskName}";
    private const string TimeProviderTaskExtensionsFullyQualified = $"{System}.{Threading}.{Tasks}.{TimeProviderTaskExtensions}";

    /// <summary>
    /// Marks the brace-less block which <see cref="VisitReturnStatement"/> produces for
    /// <c>return TaskReturningAsync();</c> (<c>TaskReturning(); return;</c>) so that
    /// <see cref="Process"/> can recognize the expansion and drop the redundant
    /// <c>return;</c> when it ends the method body.
    /// </summary>
    private static readonly SyntaxAnnotation ExpandedReturnAnnotation = new(nameof(ExpandedReturnAnnotation));

    private readonly bool disableNullable = disableNullable;
    private readonly bool preserveProgress = preserveProgress;
    private readonly HashSet<IParameterSymbol> removedParameters = [];

    /// <summary>
    /// Stores symbols which have been changed from Memory to Span.
    /// </summary>
    private readonly HashSet<ISymbol> changedMemoryToSpan = [];

    /// <summary>
    /// Stores symbols which have not been changed from Memory to Span, but their invocations should append .Span.
    /// </summary>
    private readonly HashSet<ISymbol> changeMemoryToSpan = [];

    private readonly Dictionary<string, string> renamedLocalFunctions = [];
    private readonly ImmutableArray<ReportedDiagnostic>.Builder diagnostics = ImmutableArray.CreateBuilder<ReportedDiagnostic>();
    private readonly Stack<ExpressionSyntax> replaceInInvocation = new();
    private bool yielding;
    private (ISet<string> EnumerableMembers, ISet<string> QueryableMembers)? linqMembers;
    private bool droppingAsync;
    private bool callingSpanProperty;

    private enum SyncOnlyDirectiveType
    {
        None,
        SyncOnly,
        NotSyncOnly,
        Invalid,
    }

    private enum SpecialMethod
    {
        None,
        FromResult,
        Delay,
        Drop,
    }

    /// <summary>
    /// Gets the diagnostics messages.
    /// </summary>
    public ImmutableArray<ReportedDiagnostic> Diagnostics => diagnostics.ToImmutable();

    /// <inheritdoc/>
    public override SyntaxNode? VisitConditionalAccessExpression(ConditionalAccessExpressionSyntax node)
    {
        var chain = new List<ExtensionExprSymbol>();
        var curNode = node;

        ExtensionExprSymbol? GetExtensionExprSymbol(InvocationExpressionSyntax invocation)
            => GetSymbol(invocation) is not IMethodSymbol { IsExtensionMethod: true, ReturnType: { } returnType }
                ? null
                : new(invocation, returnType);

        while (curNode is { WhenNotNull: { } whenNotNull })
        {
            var ext = whenNotNull switch
            {
                InvocationExpressionSyntax ies => GetExtensionExprSymbol(ies),
                ConditionalAccessExpressionSyntax { Expression: InvocationExpressionSyntax ies } => GetExtensionExprSymbol(ies),
                _ => null,
            };

            if (ext is not null)
            {
                chain.Add(ext);
            }

            curNode = whenNotNull as ConditionalAccessExpressionSyntax;
        }

        if (chain.Count == 0)
        {
            return base.VisitConditionalAccessExpression(node)!;
        }

        var leftOfTheDot = (ExpressionSyntax)Visit(node.Expression)!;

        TypeSyntax GetNullableObject()
            => MaybeNullableType(IdentifierName(Object));

        BinaryExpressionSyntax CheckNull(ExpressionSyntax expr) => BinaryExpression(
            SyntaxKind.EqualsExpression,
            CastExpression(GetNullableObject(), expr).AppendSpace(),
            LiteralExpression(SyntaxKind.NullLiteralExpression).PrependSpace());

        var withoutParentheses = RemoveParentheses(node.Expression);
        var expr = withoutParentheses switch
        {
            CastExpressionSyntax ces => ces.Type,
            _ => withoutParentheses,
        };

        var argumentType = GetSymbol(expr) ?? throw new InvalidOperationException("Can't process");
        var funcArgumentType = GetReturnType(argumentType);

        IdentifierNameSyntax toCheckForNullExpr;
        GenericNameSyntax? funcExpr = null;

        var statements = new List<StatementSyntax>();
        var parameter = Identifier("param");

        if (leftOfTheDot is IdentifierNameSyntax ins && chain.Count == 1)
        {
            toCheckForNullExpr = ins;
        }
        else
        {
            var argumentTypeExpr = Qualify(funcArgumentType);

            var separated = SeparatedList([MaybeNullableType(argumentTypeExpr), MaybeNullableType(Qualify(chain[^1].ReturnType))]);

            var type = TypeArgumentList(separated);
            funcExpr = GenericName(
                Identifier(Global(SystemFunc)),
                type);

            toCheckForNullExpr = IdentifierName(parameter);
        }

        ExpressionSyntax lastExpression = null!;

        for (var i = 0; i < chain.Count; i++)
        {
            var (callSymbol, returnType) = chain[i];

            ExpressionSyntax firstArgument = funcArgumentType.IsValueType
                ? MemberAccessExpression(
                    SyntaxKind.SimpleMemberAccessExpression,
                    toCheckForNullExpr,
                    IdentifierName(nameof(Nullable<>.Value)))
                : toCheckForNullExpr;
            replaceInInvocation.Push(firstArgument);
            var unwrappedExpr = (InvocationExpressionSyntax)Visit(callSymbol);

            if (i == chain.Count - 1)
            {
                ExpressionSyntax condition = funcArgumentType.IsValueType
                    ? PrefixUnaryExpression(
                        SyntaxKind.LogicalNotExpression,
                        MemberAccessExpression(
                            SyntaxKind.SimpleMemberAccessExpression,
                            toCheckForNullExpr,
                            IdentifierName(nameof(Nullable<>.HasValue))))
                    : CheckNull(toCheckForNullExpr);
                var castTo = MaybeNullableType(Qualify(returnType), returnType.IsValueType);

                var conditional = ConditionalExpression(
                    condition.AppendSpace(),
                    CastExpression(castTo, LiteralExpression(SyntaxKind.NullLiteralExpression)).PrependSpace().AppendSpace(),
                    unwrappedExpr.PrependSpace());

                lastExpression = conditional;

                statements.Add(ReturnStatement(conditional.PrependSpace()));
                continue;
            }

            var returnNullStatement = ReturnStatement(LiteralExpression(SyntaxKind.NullLiteralExpression).PrependSpace());

            var ifBlock = ((ICollection<StatementSyntax>)[returnNullStatement]).CreateBlock(3);
            var ifStatement = IfStatement(Token(SyntaxKind.IfKeyword), Token(SyntaxKind.OpenParenToken).PrependSpace(), CheckNull(toCheckForNullExpr), Token(SyntaxKind.CloseParenToken), ifBlock, null);
            statements.Add(ifStatement);

            var toCheckForNull = Identifier($"check{i}");
            var localType = Qualify(returnType); // reduced will return generic

            var declarator = VariableDeclarator(toCheckForNull.AppendSpace(), null, EqualsValueClause(unwrappedExpr.PrependSpace()));
            var declaration = VariableDeclaration(localType.AppendSpace(), SeparatedList([declarator]));
            var intermediaryNullCheck = LocalDeclarationStatement(declaration);

            statements.Add(intermediaryNullCheck);

            toCheckForNullExpr = IdentifierName(toCheckForNull);
        }

        if (funcExpr is null)
        {
            return ParenthesizedExpression(lastExpression);
        }

        var parameterList = ParameterList(SeparatedList([Parameter(parameter)]));
        var lambda = chain.Count == 1
            ? ParenthesizedLambdaExpression(parameterList, lastExpression)
            : ParenthesizedLambdaExpression(parameterList, statements.CreateBlock(2));

        var arguments = SeparatedList([Argument(leftOfTheDot)]);
        return InvocationExpression(ParenthesizedExpression(CastExpression(funcExpr, ParenthesizedExpression(lambda))), ArgumentList(arguments));
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitGenericName(GenericNameSyntax node)
    {
        var @base = (GenericNameSyntax)base.VisitGenericName(node)!;

        if (GetSymbol(node) is not INamedTypeSymbol symbol)
        {
            return @base;
        }

        string? GetReplacement(INamedTypeSymbol symbol) => symbol switch
        {
            { IsMemory: true }
            => (changeMemoryToSpan.Contains(symbol) || node.Parent is ParameterSyntax
                || (node.Parent is VariableDeclarationSyntax && !IsInIterator(node)))
                    ? $"{System}.{ReplaceWithSpan(symbol)}"
                    : null,
            {
                IsIAsyncEnumerableOrIAsyncEnumerator: true,
            }

            => $"{System}.{Collections}.{Generic}.{RemoveAsync(symbol.Name)}",
            _ => null,
        };

        var replacement = symbol switch
        {
            { IsTaskOrValueTask: true, IsGenericType: true, } => @base.TypeArgumentList.Arguments[0],
            _ when GetReplacement(symbol) is { } name => @base.WithIdentifier(Identifier(Global(name))),
            _ => null,
        };

        return replacement is null ? @base : replacement.WithTriviaFrom(@base);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitIdentifierName(IdentifierNameSyntax node)
    {
        if (renamedLocalFunctions.TryGetValue(node.Identifier.ValueText, out var newName))
        {
            return node.WithIdentifier(Identifier(newName));
        }

        // A statement or an argument which mentions a removed CancellationToken is dropped whole,
        // but an expression such as a catch filter has to keep its shape. CancellationToken.None
        // stands in for the parameter: it is never cancelled, which is what the synchronized
        // method does.
        if (GetSymbol(node) is IParameterSymbol { Type: INamedTypeSymbol { IsCancellationToken: true } } parameter
            && removedParameters.Contains(parameter))
        {
            return IdentifierName(Global("System.Threading.CancellationToken.None")).WithTriviaFrom(node);
        }

        return base.VisitIdentifierName(node);
    }

    public override SyntaxNode? VisitLocalFunctionStatement(LocalFunctionStatementSyntax node)
    {
        var @base = (LocalFunctionStatementSyntax)base.VisitLocalFunctionStatement(node)!;

        if (SemanticModel.GetTypeInfo(node.ReturnType).Type is not INamedTypeSymbol symbol)
        {
            return @base;
        }

        var newNode = @base;

        var identifier = @base.Identifier;
        if (identifier.ValueText.EndsWithAsync())
        {
            var newName = RemoveAsync(identifier.ValueText);
            renamedLocalFunctions.Add(identifier.ValueText, newName);
            newNode = @base.WithIdentifier(Identifier(newName));
        }

        var nonEmptyAttributes = List(@base.AttributeLists.Where(z => z.Attributes.Any()));

        return newNode
            .WithReturnType(GetReturnType(@base.ReturnType, symbol))
            .WithModifiers(StripAsyncModifier(@base.Modifiers))
            .WithAttributeLists(nonEmptyAttributes)
            .WithTriviaFrom(@base);
    }

    public override SyntaxNode? VisitParameterList(ParameterListSyntax node)
    {
        var newNode = (ParameterListSyntax)base.VisitParameterList(node)!;
        var modifications = new Dictionary<int, Operation>();

        var ds = new DirectiveStack();
        bool IsValidParameter(ParameterSyntax ps, int i)
        {
            var leading = ps.GetLeadingTrivia();
            var extra = ProcessTrivia(leading, ds);
            if (extra.AdditionalStatements.Count > 0)
            {
                modifications.Add(i, new List<StatementSyntax>(extra.AdditionalStatements));
                modifications.Add(i + 1, true);
            }

            if (SemanticModel.GetDeclaredSymbol(ps) is not { } symbol)
            {
                return true;
            }

            var nts = symbol.Type;

            if (ShouldRemoveType(nts))
            {
                _ = removedParameters.Add(symbol);
                return false;
            }

            return true;
        }

        var invalid = node.Parameters.GetIndices((v, i) => !IsValidParameter(v, i));
        var newParams = RemoveAtRange(newNode.Parameters, invalid);

        // Whatever separates the last parameter from the closing parenthesis is trailing trivia
        // of that parameter, so removing it takes the line break with it and leaves the
        // parenthesis at the end of the line before. Hand that trivia to whichever parameter
        // ends up last instead.
        if (newParams.Count > 0
            && invalid.Contains(node.Parameters.Count - 1)
            && node.Parameters[^1].GetTrailingTrivia() is { Count: > 0 } trailing)
        {
            newParams = newParams.Replace(newParams[^1], newParams[^1].WithTrailingTrivia(trailing));
        }

        var entries
            = modifications.OrderByDescending(z => z.Key).ToArray();

        var removeTrailingEndIf = false;

        ProcessSyncOnlyEntries(entries, ref newParams, ref removeTrailingEndIf, extraParameter =>
        {
            if (extraParameter is not LocalDeclarationStatementSyntax declaration)
            {
                return null;
            }

            var id = Identifier(declaration.Declaration.Variables.Single(v => !string.IsNullOrWhiteSpace(v.Identifier.ValueText)).Identifier.ValueText);
            return Parameter(default, default, declaration.Declaration.Type, id, default);
        });

        newNode = newNode.WithParameters(newParams);

        if (removeTrailingEndIf)
        {
            newNode = newNode.WithCloseParenToken(newNode.CloseParenToken.WithLeadingTrivia(RemoveFirstEndIf(newNode.CloseParenToken.LeadingTrivia)));
        }

        return newNode;
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitParameter(ParameterSyntax node)
    {
        if (node.Type is null || GetSymbol(node.Type) is not INamedTypeSymbol namedTypeSymbol
            || SemanticModel.GetDeclaredSymbol(node) is not IParameterSymbol ps)
        {
            return (ParameterSyntax)base.VisitParameter(node)!;
        }

        if (ps.Type is INamedTypeSymbol { IsMemory: true })
        {
            _ = changedMemoryToSpan.Add(ps);
        }

        var @base = (ParameterSyntax)base.VisitParameter(node)!;

        if (@base.Type is not null

            // If type is generic
            && namedTypeSymbol is { IsGenericType: true })
        {
            // And it is System.Func
            if (namedTypeSymbol.IsSystemFunc

            // And can be converter to Action
            && ConvertFuncToAction(@base.Type, namedTypeSymbol) is { } newTypeSyntax)
            {
                return @base.WithType(newTypeSyntax.WithTriviaFrom(node.Type));
            }
        }

        // Remove [EnumeratorCancellation] attribute
        var attributeLists = default(SyntaxList<AttributeListSyntax>);
        foreach (var attributeList in node.AttributeLists)
        {
            var attributes = SeparatedList(attributeList.Attributes.Where(a => !IsEnumeratorCancellationAttribute(a)));
            if (attributes.Count > 0)
            {
                attributeLists = attributeLists.Add(attributeList.WithAttributes(attributes));
            }
        }

        return TypeAlreadyQualified(node.Type)
            ? @base
            : @base.WithAttributeLists(attributeLists).WithTriviaFrom(@base);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitMemberAccessExpression(MemberAccessExpressionSyntax node)
    {
        if (GetSymbol(node.Expression) is not { } exprSymbol)
        {
            return base.VisitMemberAccessExpression(node);
        }

        var prevCallingSpanProperty = callingSpanProperty;
        var isSpan = callingSpanProperty = GetSymbol(node) is IPropertySymbol { Name: Span, ContainingType: INamedTypeSymbol { IsMemory: true } };

        var @base = (MemberAccessExpressionSyntax)base.VisitMemberAccessExpression(node)!;

        callingSpanProperty = prevCallingSpanProperty;

        // Calling EntityFrameworkQueryableExtensions.AnyAsync(query) directly rather than as an extension
        if (exprSymbol is INamedTypeSymbol containingType
            && node.Expression is TypeSyntax
            && GetSymbol(node) is IMethodSymbol { Name: var name } && name.EndsWithAsync()
            && SyncQueryableContainer(containingType, RemoveAsync(name)) is { } container)
        {
            @base = @base.WithExpression(IdentifierName(container).WithTriviaFrom(@base.Expression));
        }

        if (isSpan && changedMemoryToSpan.Contains(exprSymbol))
        {
            return @base.Expression;
        }
        else if (@base.Name.Identifier.ValueText.EndsWithAsync())
        {
            return @base.WithName(@base.ChangeIdentifier(RemoveAsync(@base.Name.Identifier.ValueText)));
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        bool InitializedToMemory(SyntaxNode node)
            => node.Parent is EqualsValueClauseSyntax { Parent: VariableDeclaratorSyntax { } z }
            && SemanticModel.GetDeclaredSymbol(z) is ILocalSymbol { Type: INamedTypeSymbol { IsMemory: true } };

        return GetSymbol(node) is IPropertySymbol property
            && property.Type is INamedTypeSymbol { IsMemory: true }
            && (changeMemoryToSpan.Contains(exprSymbol) || InitializedToMemory(node))
                ? AppendSpan(@base)
                : @base;
    }

    public override SyntaxNode? VisitUsingStatement(UsingStatementSyntax node)
    {
        var @base = (UsingStatementSyntax)base.VisitUsingStatement(node)!;
        return @base.WithAwaitKeyword(default);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitInvocationExpression(InvocationExpressionSyntax node)
    {
        var newName = ReplaceAsync(node.Expression);
        var symbol = GetSymbol(node);

        if (symbol is null)
        {
            // A missing symbol usually means the code doesn't compile due to an error or a missing
            // reference / usings, but a call whose argument another generator supplies cannot bind
            // either, generators not seeing each other's output. An awaited ConfigureAwait has no
            // place in the synchronized method whether or not the call it follows binds, so drop
            // it by its shape, as the Async suffix is already dropped by its shape.
            var unbound = base.VisitInvocationExpression(node);

            var awaitedConfigureAwait = node is
            {
                Parent: AwaitExpressionSyntax,
                Expression: MemberAccessExpressionSyntax { Name.Identifier.ValueText: ConfigureAwait },
                ArgumentList.Arguments.Count: 1,
            };

            return awaitedConfigureAwait && unbound is InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax } rewritten
                ? KeepExpressionBeforeDot(rewritten)
                : unbound;
        }

        if (symbol is not IMethodSymbol methodSymbol)
        {
            throw new InvalidOperationException($"Could not get symbol of {node}");
        }

        if (IsCombinator(methodSymbol))
        {
            // Dropping the call would silently discard the work it waits on, so refuse the method.
            diagnostics.Add(ReportedDiagnostic.Create(NoSynchronousEquivalent, node.GetLocation(), methodSymbol.Name));
            return base.VisitInvocationExpression(node);
        }

        var changeMemoryToSpan = methodSymbol.ReturnType is INamedTypeSymbol { IsMemory: true }
            && (node.Parent is not { } parent || GetSymbol(parent) is not IMethodSymbol { ReturnType: IArrayTypeSymbol });

        var prevDroppingAsync = droppingAsync;
        droppingAsync = newName is not null;

        var @base = (InvocationExpressionSyntax)base.VisitInvocationExpression(node)!;

        droppingAsync = prevDroppingAsync;

        // Assumption here is that if there's a method like GetMemory(), there is also method called GetSpan(). Revisit if this isn't the case.
        var endsWithMemory = symbol.Name.EndsWith(Memory, StringComparison.Ordinal);

        if (changeMemoryToSpan && endsWithMemory)
        {
            _ = changedMemoryToSpan.Add(symbol);
        }

        if (newName is not null)
        {
            if (@base.Expression is IdentifierNameSyntax ins)
            {
                if (string.IsNullOrWhiteSpace(newName))
                {
                    // Should Return diagnostics message
                    return @base;
                }

                return @base.WithExpression(IdentifierName(newName));
            }
            else if (@base.Expression is GenericNameSyntax gn)
            {
                return @base.WithExpression(gn.WithIdentifier(Identifier(newName)));
            }
        }

        if (changeMemoryToSpan)
        {
            newName = ReplaceWithSpan(methodSymbol);
        }

        var reducedFromExtensionMethod = methodSymbol.IsExtensionMethod ? methodSymbol.ReducedFrom : null;

        // A member of an extension block is not a reduced extension method, so it arrives here
        // in receiver form with nothing to unwrap it. Generated files carry no using directives,
        // so leaving it that way emits a call which cannot bind. It can be invoked in static
        // form through the class the extension block sits in, which is what unwrapping produces.
        var extensionBlockContainer = GetExtensionBlockContainer(methodSymbol);

        // Handle non null conditional access expression eg. arr?.First()
        if (@base.Expression is MemberBindingExpressionSyntax
            && reducedFromExtensionMethod is not null
            && replaceInInvocation.Count > 0)
        {
            return UnwrapExtension(@base, changeMemoryToSpan, reducedFromExtensionMethod, replaceInInvocation.Pop());
        }

        // Rename direct invocation through conditional access eg. bar?.BarBarAsync()
        if (@base.Expression is MemberBindingExpressionSyntax mbe
            && reducedFromExtensionMethod is null
            && node.Expression is MemberBindingExpressionSyntax originalMbe
            && ReplaceAsync(originalMbe.Name) is { } memberBindingNewName)
        {
            return @base.WithExpression(mbe.WithName(mbe.ChangeIdentifier(memberBindingNewName)));
        }

        if (changeMemoryToSpan && reducedFromExtensionMethod is null && !endsWithMemory)
        {
            return AppendSpan(@base);
        }

        if (@base.Expression is not MemberAccessExpressionSyntax { } memberAccess)
        {
            return changeMemoryToSpan ? AppendSpan(@base) : @base;
        }

        if (methodSymbol.ReturnType is INamedTypeSymbol { IsEnumerator: true })
        {
            return @base.WithExpression(MemberAccessExpression(SyntaxKind.SimpleMemberAccessExpression, memberAccess.Expression, IdentifierName(nameof(IEnumerable.GetEnumerator)))).WithArgumentList(ArgumentList([]));
        }

        // Handle .ConfigureAwait(), .WithCancellationToken() and return the part in front of it
        if (ConfiguresAwait(methodSymbol))
        {
            return KeepExpressionBeforeDot(@base);
        }

        // Handle members of an extension block eg. entry.WriteToFile()
        if (extensionBlockContainer is not null)
        {
            return UnwrapExtension(@base, changeMemoryToSpan, methodSymbol, memberAccess.Expression, extensionBlockContainer);
        }

        // Handle an extension standing in for a method of the receiver's own type, as a polyfill
        // of Stream.DisposeAsync does: its class has no synchronous method, the receiver's type does.
        if (reducedFromExtensionMethod is not null
            && !changeMemoryToSpan
            && memberAccess.Name is IdentifierNameSyntax
            && node.Expression is MemberAccessExpressionSyntax { Expression: { } originalReceiver }
            && reducedFromExtensionMethod.Name.EndsWithAsync()
            && RemoveAsync(reducedFromExtensionMethod.Name) is { } instanceName
            && reducedFromExtensionMethod.ContainingType.GetMembers(instanceName).IsEmpty
            && HasInstanceMethod(originalReceiver, instanceName))
        {
            return Rename(instanceName);
        }

        // Handle all other extension methods eg. arr.First()
        if (reducedFromExtensionMethod is not null)
        {
            var unwrapped = UnwrapExtension(@base, changeMemoryToSpan, reducedFromExtensionMethod, memberAccess.Expression);

            if (changeMemoryToSpan && !endsWithMemory && !callingSpanProperty)
            {
                return AppendSpan(unwrapped);
            }

            return unwrapped;
        }

        if (memberAccess.Name is not SimpleNameSyntax { Identifier.ValueText: { } name })
        {
            return @base;
        }

        if (newName is null)
        {
            if (name.EndsWithAsync() || methodSymbol.ReturnType is INamedTypeSymbol { IsIAsyncEnumerableOrIAsyncEnumerator: true })
            {
                newName = RemoveAsync(name);
            }
            else
            {
                var specialMethod = IsSpecialMethod(methodSymbol);
                if (specialMethod == SpecialMethod.FromResult && @base.ArgumentList.Arguments is [var singleArg])
                {
                    return singleArg.Expression;
                }
                else if (specialMethod == SpecialMethod.Delay)
                {
                    return InvocationExpression(MemberAccessExpression(SyntaxKind.SimpleMemberAccessExpression, IdentifierName(Global("System.Threading.Thread")), IdentifierName("Sleep")), @base.ArgumentList).WithTriviaFrom(@base);
                }
                else if (specialMethod == SpecialMethod.Drop)
                {
                    return KeepExpressionBeforeDot(@base);
                }
            }
        }

        if (memberAccess.Name is GenericNameSyntax)
        {
            return @base;
        }

        return newName is null ? @base : Rename(newName);

        InvocationExpressionSyntax Rename(string name)
            => PreferArrayOverload(node, @base.WithExpression(memberAccess.WithName(IdentifierName(name))));
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitAwaitExpression(AwaitExpressionSyntax node)
    {
        if (IsStoredTask(node.Expression))
        {
            diagnostics.Add(ReportedDiagnostic.Create(AwaitedStoredTask, node.GetLocation(), node.Expression.ToString()));
        }

        var @base = (AwaitExpressionSyntax)base.VisitAwaitExpression(node)!;

        return @base.Expression.WithTriviaFrom(@base);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitParenthesizedExpression(ParenthesizedExpressionSyntax node)
    {
        var @base = (ParenthesizedExpressionSyntax)base.VisitParenthesizedExpression(node)!;
        var dropParentheses = node.Parent is not InterpolationSyntax
            && (node.Expression is AwaitExpressionSyntax
                || (node.Expression.IsKind(SyntaxKind.CoalesceExpression) && @base.Expression is not BinaryExpressionSyntax));
        return dropParentheses ? @base.Expression.WithTriviaFrom(@base) : @base;
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitAnonymousMethodExpression(AnonymousMethodExpressionSyntax node)
    {
        var @base = (AnonymousMethodExpressionSyntax)base.VisitAnonymousMethodExpression(node)!;
        return @base.WithModifiers(StripAsyncModifier(@base.Modifiers));
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitImplicitObjectCreationExpression(ImplicitObjectCreationExpressionSyntax node)
        => ReplaceObjectCreation(node, base.VisitImplicitObjectCreationExpression(node));

    public override SyntaxNode? VisitReturnStatement(ReturnStatementSyntax node)
    {
        // Replace expressions that return the task directly.
        if (node is { Expression: { } returnExpression } &&
            SemanticModel.GetTypeInfo(returnExpression).Type is INamedTypeSymbol named && named.IsNonGenericTaskOrValueTask)
        {
            var result = ExpressionToStatement(returnExpression);

            if (result is not null && node.Parent is not BlockSyntax)
            {
                // The parent is not a block, for example: if (true) return ReturnAsync();
                // We need to create a block with the expression and the return statement.
                return Block(List(
                    [
                        result.WithLeadingTrivia(Space).WithTrailingTrivia(Space),
                        ReturnStatement().WithTrailingTrivia(Space),
                    ]))
                    .WithLeadingTrivia(node.GetLeadingTrivia())
                    .WithTrailingTrivia(node.GetTrailingTrivia());
            }

            if (result is null)
            {
                return ReturnStatement()
                    .WithTrailingTrivia(node.GetTrailingTrivia())
                    .WithLeadingTrivia(node.GetLeadingTrivia());
            }

            // Create a block without the braces (eg. Return(); return;)
            return Block(List(
                [
                    result.WithTrailingTrivia(Space),
                    ReturnStatement().WithTrailingTrivia(node.GetTrailingTrivia()),
                ]))
                .WithOpenBraceToken(MissingToken(SyntaxKind.OpenBraceToken))
                .WithCloseBraceToken(MissingToken(SyntaxKind.CloseBraceToken))
                .WithAdditionalAnnotations(ExpandedReturnAnnotation);
        }

        return base.VisitReturnStatement(node);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitObjectCreationExpression(ObjectCreationExpressionSyntax node)
        => ReplaceObjectCreation(node, base.VisitObjectCreationExpression(node));

    public override SyntaxNode? VisitIfStatement(IfStatementSyntax node)
    {
        var substituteIfWithEmpty = node.Statement is ExpressionStatementSyntax es && ShouldRemoveArgument(es.Expression);
        var substituteElseWithEmpty = node.Else is ElseClauseSyntax { Statement: ExpressionStatementSyntax { Expression: { } e } } && ShouldRemoveArgument(e);

        var retVal = (IfStatementSyntax)base.VisitIfStatement(node)!;

        if (substituteIfWithEmpty)
        {
            retVal = retVal.WithStatement(Block());
        }

        if (substituteElseWithEmpty)
        {
            retVal = retVal.WithElse(ElseClause(Block()));
        }

        if (ChecksIfNegatedIsCancellationRequested(node.Condition))
        {
            retVal = retVal.WithCondition(LiteralExpression(SyntaxKind.TrueLiteralExpression));
        }

        return retVal;
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitSwitchSection(SwitchSectionSyntax node)
    {
        var @base = (SwitchSectionSyntax)base.VisitSwitchSection(node)!;
        var newStatements = Process(node.Statements, @base.Statements, new DirectiveStack());
        return @base.WithStatements(newStatements);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitBlock(BlockSyntax node)
    {
        var @base = (BlockSyntax)base.VisitBlock(node)!;

        var directiveStack = new DirectiveStack();
        var newStatements = Process(node.Statements, @base.Statements, directiveStack);

        var retVal = @base.WithStatements(newStatements);

        var lastToken = retVal.CloseBraceToken;
        var (newStatements2, newTrivia) = ProcessTrivia(node.CloseBraceToken.LeadingTrivia, directiveStack);

        var oldStatements = retVal.Statements.ToList();
        oldStatements.AddRange([.. newStatements2]);
        return retVal.WithStatements(List(oldStatements)).WithCloseBraceToken(lastToken.WithLeadingTrivia(newTrivia));
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitTypeArgumentList(TypeArgumentListSyntax node)
    {
        // Ensure that Func<Task<T>> is not removed
        var isFunc = node.Parent is { } parent
            && SemanticModel.GetTypeInfo(parent).Type is INamedTypeSymbol { IsGenericType: true, IsSystemFunc: true } n;

        // Generic method type arguments like Bar<Task<T>> are unwrapped to Bar<T>, not removed
        var isMethodTypeArgumentList = node.Parent is GenericNameSyntax gn && GetSymbol(gn) is IMethodSymbol;

        // Do not remove Task<T>, but remove Task inside a Func<>
        bool RemoveType(TypeSyntax z, int index) =>
            !(isFunc && index == node.Arguments.Count - 1 && z is GenericNameSyntax)
            && SemanticModel.GetTypeInfo(z).Type is { } type
            && !(isMethodTypeArgumentList && type is INamedTypeSymbol { IsTaskOrValueTask: true, IsGenericType: true })
            && ShouldRemoveType(type);

        var indicesToRemove = node.Arguments.GetIndices(RemoveType);

        var @base = (TypeArgumentListSyntax)base.VisitTypeArgumentList(node)!;
        var newSep = RemoveSeparators([.. @base.Arguments.GetSeparators()], indicesToRemove);

        var newArguments = SeparatedList(
            RemoveAtRange(@base.Arguments, indicesToRemove),
            newSep);
        return @base.WithArguments(newArguments);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitMethodDeclaration(MethodDeclarationSyntax node)
    {
        if (base.VisitMethodDeclaration(node) is not MethodDeclarationSyntax @base)
        {
            return default;
        }

        var returnType = node.ReturnType;

        if (SemanticModel.GetTypeInfo(returnType).Type is not INamedTypeSymbol symbol)
        {
            return @base;
        }

        var hasAsync = @base.Modifiers.Any(z => z.IsKind(SyntaxKind.AsyncKeyword));

        if (!hasAsync && !IsTypeOfInterest(symbol))
        {
            return @base;
        }

        var originalName = @base.Identifier.Text;
        var newName = SyncName(originalName);

        // A method which returned a task returns nothing once it is synchronized, so whatever
        // its documentation said about the task it returned no longer describes anything. The
        // documentation of a value which survives is left alone: it is imprecise about the task
        // it mentions, but dropping it would say less than saying it imprecisely.
        var returnsNothing = GetReturnType(@base.ReturnType, symbol)
            is PredefinedTypeSyntax { Keyword.RawKind: (int)SyntaxKind.VoidKeyword }
            or IdentifierNameSyntax { Identifier.ValueText: "void" };

        // Documentation
        var trivia = node.GetLeadingTrivia();
        var newTriviaList = trivia;
        var comments = trivia.FirstOrDefault(t => t.IsKind(SyntaxKind.SingleLineDocumentationCommentTrivia));
        var xml = comments.GetStructure();

        DocumentationCommentTriviaSyntax? comment = null;
        if (xml is DocumentationCommentTriviaSyntax syntax)
        {
            comment = syntax;
            var i = 0;
            var indicesToRemove = new List<int>();

            foreach (var commentLine in comment.Content)
            {
                if (commentLine is XmlElementSyntax xes)
                {
                    var attribute = xes.StartTag.Attributes.OfType<XmlNameAttributeSyntax>().FirstOrDefault();
                    if (attribute is not null
                        && GetSymbol(attribute.Identifier) is IParameterSymbol paramSymbol
                        && removedParameters.Contains(paramSymbol))
                    {
                        indicesToRemove.Add(i - 1); // preceding slashes
                        indicesToRemove.Add(i);
                    }
                    else if (returnsNothing
                        && xes.StartTag.Name.LocalName.ValueText.Equals("returns", StringComparison.Ordinal))
                    {
                        indicesToRemove.Add(i - 1); // preceding slashes
                        indicesToRemove.Add(i);
                    }
                }

                ++i;
            }

            var newContent = RemoveAtRange(ConvertTypesInCrefs(syntax).Content, indicesToRemove);
            comment = comment.WithContent(newContent);
            var newTrivia = Trivia(comment);
            newTriviaList = trivia.Replace(comments, newTrivia);
        }
        else
        {
            newTriviaList = ConvertTypesInCrefText(RemoveParameterDocumentationLines(trivia, removedParameters), node.SpanStart);
        }

        newTriviaList = RemovePreprocessorDirectives(newTriviaList);

        if (ShouldRemoveArrowExpression(node.ExpressionBody))
        {
            @base = @base
                .WithExpressionBody(null)
                .WithBody(CreateEmptyBody())
                .WithSemicolonToken(default);
        }

        var newReturnType = GetReturnType(@base.ReturnType, symbol);

        var attrLists = new List<AttributeListSyntax>();
        foreach (var l in @base.AttributeLists)
        {
            var leading = l.OpenBracketToken.LeadingTrivia;
            if (ProcessSyncOnlyAttributes(leading, new())
                is { Attributes.Count: > 0 } additionalAttributes2)
            {
                attrLists.AddRange(additionalAttributes2.Attributes);
            }

            if (l.Attributes.Count > 0)
            {
                attrLists.Add(l);
            }
        }

        var nonEmptyAttributes = List(attrLists);
        if (node.Modifiers is [var first, ..]
            && ProcessSyncOnlyAttributes(first.LeadingTrivia, new())
            is { Attributes.Count: > 0 } additionalAttributes)
        {
            nonEmptyAttributes = List(nonEmptyAttributes.Union(additionalAttributes.Attributes));
            var m = TokenList([first.WithLeadingTrivia(additionalAttributes.LeadingTrivia), .. @base.Modifiers.Skip(1)]);
            @base = @base.WithModifiers(m);
        }

        var retVal = @base
            .WithIdentifier(Identifier(newName))
            .WithReturnType(newReturnType)
            .WithModifiers(StripAsyncModifier(@base.Modifiers))
            .WithAttributeLists(nonEmptyAttributes)
            .WithLeadingTrivia(newTriviaList)
            ;

        return retVal;
    }

    public override SyntaxNode? VisitYieldStatement(YieldStatementSyntax node)
    {
        yielding = true;
        var @base = base.VisitYieldStatement(node);
        yielding = false;
        return @base;
    }

    public override SyntaxNode? VisitArgument(ArgumentSyntax node)
    {
        var @base = (ArgumentSyntax)base.VisitArgument(node)!;
        return GetSymbol(node.Expression) switch
        {
            ILocalSymbol { Type: INamedTypeSymbol { IsMemory: true } } ls when changeMemoryToSpan.Contains(ls) && droppingAsync => Argument(AppendSpan(node.Expression)),
            IFieldSymbol { Type: INamedTypeSymbol { IsMemory: true } } when droppingAsync => Argument(AppendSpan(node.Expression)),
            IPropertySymbol { Type: INamedTypeSymbol { IsMemory: true } } when droppingAsync => Argument(AppendSpan(node.Expression)),
            _ => @base,
        };
    }

    /// <summary>
    /// Processes SYNC_ONLY directives between the arms of a switch expression: arms in a
    /// SYNC_ONLY region are added, and arms in a !SYNC_ONLY region, or in the #else of a
    /// SYNC_ONLY one, are dropped.
    /// </summary>
    /// <inheritdoc/>
    public override SyntaxNode? VisitSwitchExpression(SwitchExpressionSyntax node)
    {
        var @base = (SwitchExpressionSyntax)base.VisitSwitchExpression(node)!;

        static bool IsSyncOnlyIf(SyntaxTrivia t)
            => t.GetStructure() is IfDirectiveTriviaSyntax { Condition: var condition }
            && GetDirectiveType(condition) != SyncOnlyDirectiveType.None;

        if (!node.Arms.Any(static a => a.GetLeadingTrivia().Any(IsSyncOnlyIf))
            && !node.CloseBraceToken.LeadingTrivia.Any(IsSyncOnlyIf))
        {
            return @base;
        }

        var directiveStack = new DirectiveStack();
        var items = new List<SyntaxNodeOrToken>();

        // Directives of dropped arms, which still pair with directives elsewhere.
        var pending = new List<SyntaxTrivia>();

        // Adds an arm, after a comma if the previous arm has none, with the trivia before it.
        void AddArm(SyntaxNode arm, List<SyntaxTrivia> before)
        {
            if (items.Count > 0 && items[^1].IsNode)
            {
                items.Add(Token(SyntaxKind.CommaToken).WithTrailingTrivia(ElasticCarriageReturnLineFeed));
            }

            items.Add(arm.WithLeadingTrivia(TriviaList([.. pending, .. before, .. arm.GetLeadingTrivia()])));
            pending.Clear();
            before.Clear();
        }

        // Returns the trivia which is not part of a SYNC_ONLY directive, after adding the arms
        // the SYNC_ONLY regions in it contain.
        List<SyntaxTrivia> AddSyncOnlyArms(SyntaxTriviaList trivia)
        {
            var kept = new List<SyntaxTrivia>();
            ProcessDirectives(trivia, directiveStack, kept, text =>
            {
                var parsed = ParseExpression($"_ switch {{\n{text}\n}}") as SwitchExpressionSyntax;
                foreach (var item in parsed?.Arms.GetWithSeparators() ?? default)
                {
                    if (item.AsNode() is { } arm)
                    {
                        // The trivia before the SYNC_ONLY region stays before its first arm.
                        AddArm(arm, kept);
                    }
                    else
                    {
                        items.Add(item);
                    }
                }
            });

            return kept;
        }

        for (var i = 0; i < node.Arms.Count; ++i)
        {
            var kept = AddSyncOnlyArms(node.Arms[i].GetLeadingTrivia());

            // An arm of a !SYNC_ONLY region, or of the #else of a SYNC_ONLY one, is not synchronous.
            if (directiveStack.IsSyncOnly == false)
            {
                pending.AddRange(kept.Where(static t => t.IsDirective));
                continue;
            }

            AddArm(@base.Arms[i].WithoutLeadingTrivia(), kept);
            if (i < @base.Arms.SeparatorCount)
            {
                items.Add(@base.Arms.GetSeparator(i));
            }
        }

        var closeBraceTrivia = AddSyncOnlyArms(node.CloseBraceToken.LeadingTrivia);

        return @base
            .WithArms(SeparatedList<SwitchExpressionArmSyntax>(items))
            .WithCloseBraceToken(@base.CloseBraceToken.WithLeadingTrivia(TriviaList([.. pending, .. closeBraceTrivia])));
    }

    public override SyntaxNode? VisitArgumentList(ArgumentListSyntax node)
    {
        ImmutableArray<IParameterSymbol>? nullableParameters = null;
        var modifications = new Dictionary<int, Operation>();

        var ds = new DirectiveStack();

        if (node.Parent is { } parent
            && GetSymbol(parent) is IMethodSymbol { Parameters: { Length: > 0 } @params })
        {
            nullableParameters = @params;
        }

        bool ShouldRemoveArgumentLocal(ArgumentSyntax arg, int index)
        {
            var byExpression = ShouldRemoveArgument(arg.Expression);

            var leading = arg.GetLeadingTrivia();
            var extra = ProcessTrivia(leading, ds);

            if (extra is { AdditionalStatements.Count: > 0 })
            {
                modifications.Add(index, new List<StatementSyntax>(extra.AdditionalStatements));
                modifications.Add(index + 1, true);
            }

            if (byExpression || nullableParameters is not { } parameters)
            {
                return byExpression;
            }

            var isParams = parameters[^1].IsParams;

            var nameColon = arg.NameColon?.Name.Identifier.ValueText;

            var param = nameColon is not null ? parameters.Single(z => z.Name == nameColon) :
                        index < parameters.Length ? parameters[index] :
                        null;

            return param is not null && ShouldRemoveType(param.Type);
        }

        var @base = (ArgumentListSyntax)base.VisitArgumentList(node)!;
        var invalid = node.Arguments.GetIndices(ShouldRemoveArgumentLocal);

        var entries = modifications.OrderByDescending(z => z.Key).ToArray();

        var newParams = RemoveAtRange(@base.Arguments, invalid);

        var removeTrailingEndIf = false;

        ProcessSyncOnlyEntries(entries, ref newParams, ref removeTrailingEndIf, extraParameter =>
        {
            return extraParameter is ExpressionStatementSyntax ess ? Argument(ess.Expression) : null;
        });

        var retval = @base.WithArguments(newParams);

        if (removeTrailingEndIf)
        {
            retval = retval.WithCloseParenToken(retval.CloseParenToken.WithLeadingTrivia(RemoveFirstEndIf(retval.CloseParenToken.LeadingTrivia)));
        }

        if (invalid.Contains(node.Arguments.Count - 1))
        {
            retval = retval.WithCloseParenToken(@base.CloseParenToken.WithLeadingTrivia());

            // The newline which followed the opening parenthesis belongs to whichever argument
            // now comes first, so it only goes when nothing is left to put on that line.
            if (newParams.Count == 0)
            {
                retval = retval.WithOpenParenToken(@base.OpenParenToken.WithTrailingTrivia());
            }
        }

        return retval;
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitForEachStatement(ForEachStatementSyntax node)
    {
        static IdentifierNameSyntax? GetIdentifier(ExpressionSyntax es) => es switch
        {
            InvocationExpressionSyntax ies => GetIdentifier(ies.Expression),
            MemberAccessExpressionSyntax mes => GetIdentifier(mes.Expression),
            IdentifierNameSyntax ins => ins,
            _ => null,
        };

        if (GetIdentifier(node.Expression) is { } identifier
            && GetSymbol(identifier) is { }
                && SemanticModel.GetDeclaredSymbol(node) is { } s)
        {
            if (s.Type is INamedTypeSymbol { IsMemory: true })
            {
                _ = changeMemoryToSpan.Add(s);
            }
        }

        var @base = (ForEachStatementSyntax)base.VisitForEachStatement(node)!;

        return TypeAlreadyQualified(node.Type)
            ? @base.WithAwaitKeyword(default)
            : @base.WithAwaitKeyword(default).WithTriviaFrom(@base);
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitForEachVariableStatement(ForEachVariableStatementSyntax node)
    {
        var @base = (ForEachVariableStatementSyntax)base.VisitForEachVariableStatement(node)!;

        return @base.WithAwaitKeyword(default).WithTriviaFrom(@base);
    }

    public override SyntaxNode? VisitParenthesizedLambdaExpression(ParenthesizedLambdaExpressionSyntax node)
        => RewriteLambda(node, (LambdaExpressionSyntax)base.VisitParenthesizedLambdaExpression(node)!);

    /// <inheritdoc/>
    public override SyntaxNode? VisitSimpleLambdaExpression(SimpleLambdaExpressionSyntax node)
        => RewriteLambda(node, (LambdaExpressionSyntax)base.VisitSimpleLambdaExpression(node)!);

    /// <inheritdoc/>
    public override SyntaxNode? VisitWhileStatement(WhileStatementSyntax node)
    {
        var @base = (WhileStatementSyntax)base.VisitWhileStatement(node)!;

        return ChecksIfNegatedIsCancellationRequested(node.Condition)
            ? @base.WithCondition(LiteralExpression(SyntaxKind.TrueLiteralExpression))
            : @base;
    }

    /// <inheritdoc/>
    public override SyntaxNode? VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
    {
        var @base = (LocalDeclarationStatementSyntax)base.VisitLocalDeclarationStatement(node)!;

        var variableTypeName = node.Declaration.Type;

        var variableType = SemanticModel
            .GetSymbolInfo(variableTypeName)
            .Symbol;

        TypeSyntax? newTypeSyntax = null;

        SeparatedSyntaxList<VariableDeclaratorSyntax>? separatedVariableNames = null;
        if (variableType is INamedTypeSymbol { IsGenericType: true, IsSystemFunc: true } namedTypeSymbol)
        {
            var newVariableNames = new List<VariableDeclaratorSyntax>();
            foreach (var variable in @base.Declaration.Variables)
            {
                newVariableNames.Add(VariableDeclarator(RemoveAsync(variable.Identifier.Text))
                    .WithTrailingTrivia(variable.Identifier.TrailingTrivia).WithInitializer(variable.Initializer));
            }

            var typeArgs = namedTypeSymbol.TypeArguments;

            if (ConvertFuncToAction(@base.Declaration.Type, namedTypeSymbol) is { } newTypeSyntax2)
            {
                newTypeSyntax = newTypeSyntax2;
            }

            if (typeArgs[^1] is INamedTypeSymbol { IsNonGenericTaskOrValueTask: true } named
                && @base.Declaration.Type is GenericNameSyntax gns)
            {
                var newType = Global("System.Action");

                var list = new List<TypeSyntax>();
                if (typeArgs.Length > 1)
                {
                    for (var i = 0; i < typeArgs.Length - 1; i++)
                    {
                        list.Add(Qualify(typeArgs[i]));
                    }

                    var originalSeparators = gns.TypeArgumentList.Arguments.GetSeparators();

                    var separatedList = SeparatedList(list, originalSeparators);
                    newTypeSyntax = GenericName(Identifier(newType), TypeArgumentList(separatedList));
                }
                else
                {
                    newTypeSyntax = IdentifierName(newType);
                }

                newTypeSyntax = newTypeSyntax.WithTriviaFrom(node.Declaration.Type);
            }

            separatedVariableNames = SeparatedList(newVariableNames, node.Declaration.Variables.GetSeparators());
        }
        else
        {
            var invalid = node.Declaration.Variables.GetIndices(RemoveDeclarator);
            if (invalid.Length > 0)
            {
                separatedVariableNames = RemoveAtRange(@base.Declaration.Variables, invalid);
            }
        }

        var retval = @base.WithAwaitKeyword(default).WithTriviaFrom(@base);
        if (separatedVariableNames is not null)
        {
            retval = retval.WithDeclaration(retval.Declaration.WithVariables(separatedVariableNames.Value));
        }

        if (newTypeSyntax is not null)
        {
            retval = retval.WithDeclaration(retval.Declaration.WithType(newTypeSyntax));
        }

        return retval;
    }

    public override SyntaxNode? VisitVariableDeclarator(VariableDeclaratorSyntax node)
    {
        // Cannot initialize Span to null, so preserving memory.
        if (SemanticModel.GetDeclaredSymbol(node) is ILocalSymbol { Type: INamedTypeSymbol { IsMemoryOrNullableMemory: true } } symbol
            && !node.InitializedToNull()
            && !IsInIterator(node))
        {
            _ = changedMemoryToSpan.Add(symbol);
        }

        var @base = (VariableDeclaratorSyntax)base.VisitVariableDeclarator(node)!;
        return @base;
    }

    public override SyntaxNode? VisitAttributeList(AttributeListSyntax node)
    {
        bool ShouldRemoveAttribute(AttributeSyntax attributeSyntax)
        {
            if (GetSymbol(attributeSyntax) is not IMethodSymbol attributeSymbol)
            {
                return true;
            }

            var attributeContainingTypeSymbol = attributeSymbol.ContainingType;

            // Is the attribute [CreateSyncVersion] attribute?
            return IsCreateSyncVersionAttribute(attributeContainingTypeSymbol);
        }

        var @base = (AttributeListSyntax)base.VisitAttributeList(node)!;
        var indices = node.Attributes.GetIndices(ShouldRemoveAttribute);
        var newList = RemoveAtRange(@base.Attributes, indices);

        return @base.WithAttributes(newList);
    }

    public override SyntaxNode? VisitBinaryExpression(BinaryExpressionSyntax node)
    {
        var @base = (BinaryExpressionSyntax)base.VisitBinaryExpression(node)!;

        // For task-valued null coalescing (eg. await (t?.DoAsync() ?? Task.CompletedTask)),
        // reduce to the side which has a synchronized version when the other side has none.
        if (node.IsKind(SyntaxKind.CoalesceExpression)
            && SemanticModel.GetTypeInfo(node).Type is INamedTypeSymbol { IsNonGenericTaskOrValueTask: true })
        {
            var removeLeft = ShouldRemoveArgument(node.Left);
            var removeRight = ShouldRemoveArgument(node.Right);

            if (removeRight && !removeLeft)
            {
                return @base.Left.WithTriviaFrom(@base);
            }

            if (removeLeft && !removeRight)
            {
                return @base.Right.WithTriviaFrom(@base);
            }
        }

        return @base;
    }

    internal static bool IsTypeOfInterest(INamedTypeSymbol symbol) => symbol switch
    {
        { IsTaskOrValueTask: true } => true,
        { IsEnumerator: true } => true,
        { IsMemory: true } => true,
        { IsIAsyncEnumerableOrIAsyncEnumerator: true } => true,
        _ => false,
    };

    /// <inheritdoc/>
    protected override SimpleNameSyntax? MapSymbol(ISymbol symbol) => symbol switch
    {
        INamedTypeSymbol { IsEnumerator: true } s
            => GenericName(IEnumerator).WithTypeArgumentList(TypeArgumentList(SeparatedList<TypeSyntax>([Qualify(s.ContainingType.TypeArguments[0])], []))),
        INamedTypeSymbol { IsTaskOrValueTask: true } s => s.IsGenericType ? Qualify(s.TypeArguments[0]) : IdentifierName("void"),
        _ => null,
    };

    /// <inheritdoc/>
    protected override string? MapTypeName(INamedTypeSymbol symbol)
        => symbol is { Name: "AsyncEnumerable" } ? Global("System.Linq.Enumerable") : null;

    private static string ReplaceWithSpan(ISymbol symbol)
        => Regex.Replace(symbol.Name, Memory, Span);

    /// <summary>
    /// Drops the invoked member and keeps the expression in front of the dot.
    /// </summary>
    /// <remarks>
    /// Whatever separated the expression from the dot described the shape of a call which is no
    /// longer there. When that is only whitespace - a line break before a chained
    /// <c>ConfigureAwait</c>, say - it goes with the call, rather than being left in front of
    /// whichever token now follows. Anything else was written by a person about the expression
    /// which remains, so all of it is kept, including the whitespace which spaces it. What
    /// followed the call - the space or line break before the colon of a conditional, say - still
    /// separates what is kept from whatever follows, so it is kept too.
    /// </remarks>
    /// <param name="invocation">The invocation of a member access to drop the member from.</param>
    /// <returns>The expression in front of the dot.</returns>
    private static ExpressionSyntax KeepExpressionBeforeDot(InvocationExpressionSyntax invocation)
    {
        var memberAccess = (MemberAccessExpressionSyntax)invocation.Expression;
        var surrounding = TriviaList([.. memberAccess.Expression.GetTrailingTrivia(), .. memberAccess.OperatorToken.LeadingTrivia]);

        var isOnlySpacing = surrounding.All(static t
            => t.IsKind(SyntaxKind.WhitespaceTrivia) || t.IsKind(SyntaxKind.EndOfLineTrivia));

        var kept = isOnlySpacing
            ? memberAccess.Expression.WithoutTrailingTrivia()
            : memberAccess.Expression.WithTrailingTrivia(surrounding);

        List<SyntaxTrivia> trailing = [.. kept.GetTrailingTrivia()];
        List<SyntaxTrivia> following = [.. invocation.GetTrailingTrivia()];

        if (following is [{ RawKind: (int)SyntaxKind.EndOfLineTrivia }, ..])
        {
            // The indentation which stood in front of the dropped member would end a line, and a
            // line which a directive already ends needs no second break.
            while (trailing is [.., { RawKind: (int)SyntaxKind.WhitespaceTrivia }])
            {
                trailing.RemoveAt(trailing.Count - 1);
            }

            if (trailing is [.., var last] && (last.IsKind(SyntaxKind.EndOfLineTrivia) || last.IsDirective))
            {
                following.RemoveAt(0);
            }
        }

        return kept.WithTrailingTrivia(TriviaList([.. trailing, .. following]));
    }

    private static void ProcessSyncOnlyEntries<TNode>(KeyValuePair<int, Operation>[] entries, ref SeparatedSyntaxList<TNode> separatedItems, ref bool removeTrailingEndIf, Func<StatementSyntax, TNode?> createNewListItem)
        where TNode : SyntaxNode
    {
        foreach (var extraParameterGroup in entries)
        {
            var index = extraParameterGroup.Key;

            if (extraParameterGroup.Value.Value is List<StatementSyntax> newStatements)
            {
                separatedItems = separatedItems.RemoveAt(index);
                foreach (var extraParameter in newStatements)
                {
                    if (createNewListItem(extraParameter) is not { } newItem)
                    {
                        continue;
                    }

                    separatedItems = separatedItems.Insert(index, newItem);
                }
            }
            else
            {
                if (index >= separatedItems.Count)
                {
                    removeTrailingEndIf = true;
                    continue;
                }

                var pRemoveEndIf = separatedItems[index];
                separatedItems = separatedItems.RemoveAt(index);
                var leadingTrivia = pRemoveEndIf.GetLeadingTrivia();

                var newLeadingTrivia = RemoveFirstEndIf(leadingTrivia);

                pRemoveEndIf = pRemoveEndIf.WithLeadingTrivia(newLeadingTrivia);
                separatedItems = separatedItems.Insert(index, pRemoveEndIf);
            }
        }
    }

    /// <summary>
    /// Drops the documentation of parameters which were removed, working on the comment text
    /// rather than on a parsed documentation comment.
    /// </summary>
    /// <remarks>
    /// A project which produces no XML documentation file compiles with
    /// <see cref="DocumentationMode.None"/>, and its documentation comments are then ordinary
    /// comment trivia. There is nothing to walk in that case, so the lines are matched as text.
    /// A <c>param</c> element split across several lines is left alone.
    /// </remarks>
    /// <param name="trivia">Leading trivia of the method.</param>
    /// <param name="removedParameters">Parameters which the synchronized method does not take.</param>
    /// <returns>The trivia without the documentation of removed parameters.</returns>
    private static SyntaxTriviaList RemoveParameterDocumentationLines(SyntaxTriviaList trivia, HashSet<IParameterSymbol> removedParameters)
    {
        if (removedParameters.Count == 0)
        {
            return trivia;
        }

        var kept = new List<SyntaxTrivia>();

        for (var i = 0; i < trivia.Count; ++i)
        {
            var current = trivia[i];

            if (current.IsKind(SyntaxKind.SingleLineCommentTrivia) && DocumentsRemovedParameter(current.ToString(), removedParameters))
            {
                // The indent belongs to the line being dropped, and so does the break which ends it.
                if (kept.Count > 0 && kept[^1].IsKind(SyntaxKind.WhitespaceTrivia))
                {
                    kept.RemoveAt(kept.Count - 1);
                }

                if (i + 1 < trivia.Count && trivia[i + 1].IsKind(SyntaxKind.EndOfLineTrivia))
                {
                    ++i;
                }

                continue;
            }

            kept.Add(current);
        }

        return TriviaList(kept);
    }

    private static SimpleNameSyntax? GetCrefTypeName(CrefSyntax cref) => cref switch
    {
        NameMemberCrefSyntax { Name: SimpleNameSyntax name } => name,
        NameMemberCrefSyntax { Name: QualifiedNameSyntax qualified } => qualified.Right,
        NameMemberCrefSyntax { Name: AliasQualifiedNameSyntax aliasQualified } => aliasQualified.Name,
        QualifiedCrefSyntax { Member: NameMemberCrefSyntax member } => GetCrefTypeName(member),
        _ => null,
    };

    private static bool DocumentsRemovedParameter(string commentText, HashSet<IParameterSymbol> removedParameters)
    {
        var match = Regex.Match(commentText, @"^\s*///\s*<param\s+name\s*=\s*""([^""]+)""");

        if (!match.Success)
        {
            return false;
        }

        var name = match.Groups[1].Value;

        foreach (var parameter in removedParameters)
        {
            if (string.Equals(parameter.Name, name, StringComparison.Ordinal))
            {
                return true;
            }
        }

        return false;
    }

    /// <summary>
    /// Finds the class an extension block sits in, for a method invoked on its receiver.
    /// Returns null for anything else, including extension methods written the classic way,
    /// which arrive already reduced and are unwrapped through their own path.
    /// </summary>
    /// <param name="methodSymbol">Method being invoked.</param>
    /// <returns>The enclosing class, or null.</returns>
    private static INamedTypeSymbol? GetExtensionBlockContainer(IMethodSymbol methodSymbol)
    {
#if ROSLYN_5_0_OR_GREATER
        if (methodSymbol.IsStatic || methodSymbol.ContainingType?.ContainingType is not { } enclosing)
        {
            return null;
        }

        foreach (var reference in methodSymbol.ContainingType.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is ExtensionBlockDeclarationSyntax)
            {
                return enclosing;
            }
        }
#endif
        return null;
    }

    /// <summary>
    /// Checks for the task combinators, which wait on several operations at once. Synchronous
    /// code has no equivalent: the operations have already run to completion one by one.
    /// </summary>
    private static bool IsCombinator(IMethodSymbol methodSymbol)
        => methodSymbol is { Name: WhenAll or WhenAny, ContainingType.IsNonGenericTaskOrValueTask: true };

    private static SpecialMethod IsSpecialMethod(IMethodSymbol methodSymbol) => methodSymbol switch
    {
        { Name: Delay, ContainingType.IsNonGenericTaskOrValueTask: true } => SpecialMethod.Delay,
        { Name: FromResult, ContainingType.IsNonGenericTaskOrValueTask: true } => SpecialMethod.FromResult,
        { IsAsTask: true } => SpecialMethod.Drop,
        { Name: WaitAsync, ReceiverType: INamedTypeSymbol { IsTaskOrValueTask: true } } => SpecialMethod.Drop,
        _ => SpecialMethod.None,
    };

    /// <summary>
    /// Emits statements recovered from a SYNC_ONLY region. When the statement following the
    /// region is dropped, its remaining non-whitespace trivia would be lost, so it is
    /// preserved as trailing trivia of the last recovered statement.
    /// </summary>
    private static void AddSyncOnlyStatements(
        List<StatementSyntax> newStatements,
        SyntaxList<StatementSyntax> syncOnlyStatements,
        IList<SyntaxTrivia> orphanedTrivia)
    {
        for (var i = 0; i < syncOnlyStatements.Count; ++i)
        {
            var syncOnlyStatement = syncOnlyStatements[i];

            if (i == syncOnlyStatements.Count - 1 && orphanedTrivia.Count > 0)
            {
                var trailingTrivia = syncOnlyStatement.GetTrailingTrivia().ToList();
                trailingTrivia.AddRange(orphanedTrivia.Where(t => !t.IsKind(SyntaxKind.WhitespaceTrivia)));
                syncOnlyStatement = syncOnlyStatement.WithTrailingTrivia(trailingTrivia);
            }

            newStatements.Add(syncOnlyStatement);
        }
    }

    /// <summary>
    /// Unwraps the expansion marked with <see cref="ExpandedReturnAnnotation"/> when it is the
    /// last statement of the method body: nothing follows it, so the <c>return;</c> is redundant
    /// and only the invocation is kept.
    /// </summary>
    private static StatementSyntax UnwrapTrailingReturn(StatementSyntax statement, StatementSyntax rewritten)
    {
        if (statement.Parent is not BlockSyntax { Parent: MethodDeclarationSyntax }
            || !rewritten.HasAnnotation(ExpandedReturnAnnotation)
            || rewritten is not BlockSyntax { Statements: [{ } result, ReturnStatementSyntax { Expression: null } lastReturn] })
        {
            return rewritten;
        }

        return result.WithTrailingTrivia(lastReturn.GetTrailingTrivia());
    }

    /// <summary>
    /// Checks whether the statement contains preprocessor directives anywhere past its leading
    /// trivia (e.g. an <c>#endif</c> between the <c>if</c> header and its block). Dropping such
    /// a statement would emit unbalanced directives, because only leading trivia is preserved.
    /// </summary>
    private static bool ContainsInteriorDirective(StatementSyntax statement)
        => statement.DescendantTrivia()
            .Skip(statement.GetLeadingTrivia().Count)
            .Any(t => t.IsDirective);

    private static SyntaxTokenList StripAsyncModifier(SyntaxTokenList list)
        => TokenList(list.Where(z => !z.IsKind(SyntaxKind.AsyncKeyword)));

    private static string RemoveAsync(string original)
        => Regex.Replace(original, "Async", string.Empty);

    /// <summary>
    /// Gets the name of the synchronous version of a method: without its trailing Async, as
    /// calls to it are renamed, or without every Async when it has none to drop, as
    /// GetAsyncEnumerator becomes GetEnumerator.
    /// </summary>
    private static string SyncName(string name)
        => TryStripAsync(name, out var stripped) ? stripped : RemoveAsync(name);

    /// <summary>
    /// Gets a value indicating whether a method configures how the task it is called on is
    /// awaited, as ConfigureAwait does, rather than starting an operation of its own.
    /// </summary>
    private static bool ConfiguresAwait(IMethodSymbol method)
        => method is { IsTaskExtension: true, Name: not (MoveNextAsync or DisposeAsync) };

    private static bool HasSyncMethod(IMethodSymbol ms)
        => ms.Name.EndsWith("Async", StringComparison.Ordinal)
        && ms.ContainingType is { } type
        && type.GetMembers(RemoveAsync(ms.Name))
            .OfType<IMethodSymbol>()
            .Any(m => m.Parameters.Length == ms.Parameters.Length
                      && m.Parameters.Zip(ms.Parameters, (p1, p2) => SymbolEqualityComparer.Default.Equals(p1, p2))
                          .All(z => z));

    /// <summary>
    /// Checks whether a node sits in an iterator, whose locals may have to survive a
    /// <c>yield return</c>, which a span can't.
    /// </summary>
    private static bool IsInIterator(SyntaxNode node)
        => node.FirstAncestorOrSelf<SyntaxNode>(static n => n is BaseMethodDeclarationSyntax or LocalFunctionStatementSyntax or AccessorDeclarationSyntax or AnonymousFunctionExpressionSyntax) is { } function
        && function.DescendantNodes(n => n == function || n is not (LocalFunctionStatementSyntax or AnonymousFunctionExpressionSyntax))
            .OfType<YieldStatementSyntax>()
            .Any();

    private static bool CanDropIf(IfStatementSyntax ifStatement)
        => ifStatement.Statement is BlockSyntax { Statements.Count: 0 } or null
        && (ifStatement.Else is null || CanDropElse(ifStatement.Else))
        && ifStatement.Condition is BinaryExpressionSyntax or LiteralExpressionSyntax;

    private static bool CanDropSwitch(SwitchStatementSyntax switchStatement)
        => switchStatement.Sections.All(CanDropSwitchSection);

    private static bool CanDropSwitchSection(SwitchSectionSyntax section)
        => section.Statements is { Count: 0 } || section.Statements[0] is BreakStatementSyntax;

    private static bool CanDropElse(ElseClauseSyntax @else)
        => @else.Statement switch
        {
            BlockSyntax { Statements.Count: 0 } => true,
            IfStatementSyntax @if => CanDropIf(@if),
            _ => false,
        };

    private static bool IsCreateSyncVersionAttribute(INamedTypeSymbol s)
        => s.ToDisplayString() == SyncMethodSourceGenerator.QualifiedCreateSyncVersionAttribute;

    private static SyntaxList<TNode> RemoveAtRange<TNode>(SyntaxList<TNode> list, IEnumerable<int> indices)
        where TNode : SyntaxNode
    {
        var newContent = list;

        foreach (var z in indices.OrderByDescending(z => z))
        {
            newContent = newContent.RemoveAt(z);
        }

        return newContent;
    }

    private static List<SyntaxToken> RemoveSeparators(List<SyntaxToken> separators, int[] indicesToRemove)
    {
        var separatorCount = separators.Count;
        var removeLast = indicesToRemove.Contains(separators.Count);

        var newSep = separators.Select((z, i) => new { Item = z, Index = i })
            .Where(z => !indicesToRemove.Contains(z.Index))
            .Select(z => z.Item).ToList();

        if (removeLast && newSep.Count > 0)
        {
            newSep.RemoveAt(newSep.Count - 1);
        }

        return newSep;
    }

    private static SeparatedSyntaxList<TNode> RemoveAtRange<TNode>(SeparatedSyntaxList<TNode> list, IEnumerable<int> indices)
        where TNode : SyntaxNode
    {
        var newContent = list;
        foreach (var z in indices.OrderByDescending(z => z))
        {
            newContent = newContent.RemoveAt(z);
        }

        return newContent;
    }

    private static List<INamedTypeSymbol> GetInterfaces(ITypeSymbol symbol)
    {
        var list = new List<INamedTypeSymbol>(symbol.Interfaces);
        if (symbol.BaseType is { } baseType)
        {
            list.AddRange(GetInterfaces(baseType));
        }

        return list;
    }

    private static BlockSyntax CreateEmptyBody()
        => Block().WithCloseBraceToken(
            Token(SyntaxKind.CloseBraceToken)
            .PrependSpace());

    private static ITypeSymbol GetReturnType(ISymbol symbol) => symbol switch
    {
        IFieldSymbol fs => fs.Type,
        IPropertySymbol ps => ps.Type,
        ITypeSymbol ts => ts,
        ILocalSymbol ls => ls.Type,
        IParameterSymbol ps => ps.Type,
        IMethodSymbol ms => ms.ReturnType,
        IDiscardSymbol ds => ds.Type,
        IEventSymbol es => es.Type,
        _ => throw new NotSupportedException($"Can't process {symbol}"),
    };

    private static ExpressionSyntax RemoveParentheses(ExpressionSyntax condition)
    {
        var node = condition;
        while (node is ParenthesizedExpressionSyntax p)
        {
            node = p.Expression;
        }

        return node;
    }

    private static bool CanDropEmptyStatement(StatementSyntax statement)
        => statement switch
        {
            IfStatementSyntax @if => CanDropIf(@if),
            SwitchStatementSyntax s => CanDropSwitch(s),
            _ => false,
        };

    private static SyncOnlyDirectiveType GetDirectiveType(ExpressionSyntax condition) => condition switch
    {
        IdentifierNameSyntax { Identifier.ValueText: SyncOnly } => SyncOnlyDirectiveType.SyncOnly,
        PrefixUnaryExpressionSyntax { Operand: IdentifierNameSyntax { Identifier.ValueText: SyncOnly }, OperatorToken.RawKind: (int)SyntaxKind.ExclamationToken } => SyncOnlyDirectiveType.NotSyncOnly,
        PrefixUnaryExpressionSyntax pue => GetDirectiveType(pue.Operand),
        ParenthesizedExpressionSyntax pe => GetDirectiveType(pe.Expression),
        BinaryExpressionSyntax be
            => GetDirectiveType(be.Left) == SyncOnlyDirectiveType.None
            && GetDirectiveType(be.Right) == SyncOnlyDirectiveType.None
                ? SyncOnlyDirectiveType.None
                : SyncOnlyDirectiveType.Invalid,
        _ => SyncOnlyDirectiveType.None,
    };

    private static bool TryReplaceObjectCreation(BaseObjectCreationExpressionSyntax node, ISymbol? symbol, out SyntaxNode? replacement)
    {
        if (symbol is IMethodSymbol { ReceiverType: INamedTypeSymbol { IsValueTask: true, IsGenericType: true } }
            && node.ArgumentList is { Arguments: [var singleArg] })
        {
            replacement = singleArg.Expression;
            return true;
        }

        replacement = default;
        return false;
    }

    private static bool TryStripAsync(string str, [NotNullWhen(true)] out string? stripped)
    {
        if (str.EndsWithAsync())
        {
            stripped = str[..^5];
            return true;
        }

        stripped = null;
        return false;
    }

    private static List<SyntaxTrivia> RemoveFirstEndIf(SyntaxTriviaList list)
    {
        var newLeadingTrivia = new List<SyntaxTrivia>();

        var removed = false;
        foreach (var st in list)
        {
            if (!removed && st.IsKind(SyntaxKind.EndIfDirectiveTrivia))
            {
                removed = true;
                newLeadingTrivia.Add(ElasticCarriageReturnLineFeed);
                continue;
            }

            newLeadingTrivia.Add(st);
        }

        return newLeadingTrivia;
    }

    /// <summary>
    /// Converts crefs to the asynchronous enumeration types, working on the comment text rather
    /// than on a parsed documentation comment.
    /// </summary>
    /// <remarks>
    /// This is best effort, and narrower than the parsed path: only a double quoted cref with
    /// <c>{T}</c> type arguments, unqualified or qualified with <c>System.Collections.Generic</c>,
    /// is recognized. An unqualified name is converted only when it resolves to the asynchronous
    /// type where the method is declared, so a type of the project's own keeps its cref.
    /// </remarks>
    /// <param name="trivia">Leading trivia of the method.</param>
    /// <param name="position">Where the method is declared in the original tree.</param>
    /// <returns>The trivia with the crefs converted.</returns>
    private SyntaxTriviaList ConvertTypesInCrefText(SyntaxTriviaList trivia, int position)
    {
        var converted = trivia.Select(t =>
        {
            var text = t.ToString();

            // Ordinary comments share the trivia kind, but are not documentation.
            if (!t.IsKind(SyntaxKind.SingleLineCommentTrivia) || !text.StartsWith("///", StringComparison.Ordinal))
            {
                return t;
            }

            var newText = Regex.Replace(
                text,
                @"(cref\s*=\s*""(global::)?(System\.Collections\.Generic\.)?I)Async(Enumera(?:ble|tor))(\{[^{}""]+\}"")",
                m => NamesAsyncEnumerationType(m, position) ? m.Groups[1].Value + m.Groups[4].Value + m.Groups[5].Value : m.Value);
            return string.Equals(text, newText, StringComparison.Ordinal) ? t : Comment(newText);
        });

        return TriviaList(converted);
    }

    private bool NamesAsyncEnumerationType(Match match, int position)
    {
        if (match.Groups[3].Success)
        {
            return true;
        }

        // global:: without the namespace names a type in the global namespace.
        if (match.Groups[2].Success)
        {
            return false;
        }

        return SemanticModel.LookupSymbols(position, name: "IAsync" + match.Groups[4].Value)
            .OfType<INamedTypeSymbol>()
            .FirstOrDefault(s => s.Arity == 1) is { IsIAsyncEnumerableOrIAsyncEnumerator: true };
    }

    private DocumentationCommentTriviaSyntax ConvertTypesInCrefs(DocumentationCommentTriviaSyntax comment)
    {
        // Only the type name changes: the synchronous type shares the namespace of the asynchronous
        // one, so the cref resolves however it was qualified.
        var names = comment.DescendantNodes()
            .OfType<XmlCrefAttributeSyntax>()
            .Where(a => GetSymbol(a.Cref) is INamedTypeSymbol { IsIAsyncEnumerableOrIAsyncEnumerator: true })
            .Select(a => GetCrefTypeName(a.Cref))
            .OfType<GenericNameSyntax>()
            .ToList();

        return names.Count == 0
            ? comment
            : comment.ReplaceNodes(names, (original, _) => original.WithIdentifier(
                Identifier(original.Identifier.LeadingTrivia, RemoveAsync(original.Identifier.ValueText), original.Identifier.TrailingTrivia)));
    }

    private TypeSyntax GetReturnType(TypeSyntax returnType, INamedTypeSymbol symbol) => (returnType switch
    {
        IdentifierNameSyntax => Qualify(symbol),
        _ => returnType,
    }).WithTriviaFrom(returnType);

    private TypeSyntax? ConvertFuncToAction(TypeSyntax originalType, INamedTypeSymbol namedTypeSymbol)
    {
        var typeArgs = namedTypeSymbol.TypeArguments;

        if (typeArgs[^1] is not INamedTypeSymbol lastTypeArgument
            || originalType is not GenericNameSyntax gns)
        {
            return null;
        }

        if (lastTypeArgument.IsSystemFunc)
        {
            if (ConvertFuncToAction(gns.TypeArgumentList.Arguments[^1], lastTypeArgument) is not { } child)
            {
                return null;
            }

            var newList = (List<TypeSyntax>)[.. gns.TypeArgumentList.Arguments];
            newList.RemoveAt(newList.Count - 1);
            newList.Add(child);
            var newSeparatedList = SeparatedList(newList, gns.TypeArgumentList.Arguments.GetSeparators());
            var res = gns.WithTypeArgumentList(TypeArgumentList(newSeparatedList));
            return res;
        }
        else if (!lastTypeArgument.IsNonGenericTaskOrValueTask)
        {
            return null;
        }

        TypeSyntax newTypeSyntax;
        var newType = Global("System.Action");

        var list = new List<TypeSyntax>();
        if (typeArgs.Length > 1)
        {
            // Func<something, Task> => Action<something>
            for (var i = 0; i < typeArgs.Length - 1; i++)
            {
                list.Add(Qualify(typeArgs[i]));
            }

            var originalSeparators = (List<SyntaxToken>)[.. gns.TypeArgumentList.Arguments.GetSeparators()];

            if (originalSeparators.Count > 0 && list.Count == originalSeparators.Count)
            {
                originalSeparators.RemoveAt(originalSeparators.Count - 1);
            }

            var separatedList = SeparatedList(list, originalSeparators);
            newTypeSyntax = GenericName(Identifier(newType), TypeArgumentList(separatedList));
        }
        else
        {
            // Func<Task> => Action
            newTypeSyntax = IdentifierName(newType);
        }

        return newTypeSyntax;
    }

    private bool EndsWithAsync(ExpressionSyntax expression) => expression switch
    {
        IdentifierNameSyntax id => ReplaceAsync(id) is not null,
        MemberAccessExpressionSyntax m => EndsWithAsync(m.Name) || EndsWithAsync(m.Expression),
        InvocationExpressionSyntax ie => EndsWithAsync(ie.Expression),
        GenericNameSyntax gn => ReplaceAsync(gn) is not null,
        _ => false,
    };

    private string? ReplaceAsync(ExpressionSyntax expression) => expression switch
    {
        IdentifierNameSyntax id => TryReplaceIdentifier(id),
        MemberAccessExpressionSyntax m when ReplaceAsync(m.Name) is { } newName => newName,
        InvocationExpressionSyntax ie => ReplaceAsync(ie.Expression),
        GenericNameSyntax gn when TryStripAsync(gn.Identifier.Text, out var newName) => newName,
        _ => null,
    };

    private string? TryReplaceIdentifier(IdentifierNameSyntax id)
    {
        if (id.Identifier.ValueText is WaitAsync)
        {
            var symbol = SemanticModel.GetSymbolInfo(id).Symbol as IMethodSymbol;
            if (symbol?.ContainingType?.ToDisplayString() is { } containingType)
            {
                if (containingType.StartsWith(TaskFullyQualified, StringComparison.Ordinal) ||
                    containingType.StartsWith(TimeProviderTaskExtensionsFullyQualified, StringComparison.Ordinal))
                {
                    return null;
                }
            }
        }

        return TryStripAsync(id.Identifier.ValueText, out var newName) ? newName : null;
    }

    /// <summary>
    /// Gets the type holding the sync counterpart of a method on a *QueryableExtensions class such as
    /// EntityFrameworkQueryableExtensions, when that counterpart lives in System.Linq rather than beside
    /// the async method, as EF Core's ExecuteDelete does.
    /// </summary>
    /// <returns>The fully qualified System.Linq type, or <see langword="null"/> to keep the containing type.</returns>
    private string? SyncQueryableContainer(INamedTypeSymbol containingType, string newName)
    {
        if (!containingType.Name.EndsWith("QueryableExtensions", StringComparison.Ordinal)
            || !containingType.GetMembers(newName).IsEmpty)
        {
            return null;
        }

        var (enumerableMembers, queryableMembers) = linqMembers ??= SemanticModel.Compilation.GetLinqMembers();

        return queryableMembers.Contains(newName) ? Global("System.Linq.Queryable") :
               enumerableMembers.Contains(newName) ? Global("System.Linq.Enumerable") :
               null;
    }

    /// <summary>
    /// A memory over part of an array would become a span over it. Where the receiver has an
    /// overload taking the array, offset and count, those are passed instead: a receiver with only
    /// the array overloads, as Stream on .NET Framework, cannot take the span, and one which has
    /// both may implement the span overload by copying through an array.
    /// </summary>
    private InvocationExpressionSyntax PreferArrayOverload(InvocationExpressionSyntax node, InvocationExpressionSyntax invocation)
    {
        if (!node.ArgumentList.Arguments.Any(a => GetSymbol(a.Expression) is IMethodSymbol method && IsArraySliceAsMemory(method)))
        {
            return invocation;
        }

        var arguments = invocation.ArgumentList.Arguments;

        // Unwrapping the extension leaves the whole qualified name in one identifier.
        var index = arguments.IndexOf(static a => a.Expression is InvocationExpressionSyntax
        {
            Expression: var callee,
            ArgumentList.Arguments.Count: 3,
        }
            && callee.ToString().EndsWith(".AsSpan", StringComparison.Ordinal));

        if (index < 0)
        {
            return invocation;
        }

        var replaced = arguments[index];
        var slice = ((InvocationExpressionSyntax)replaced.Expression).ArgumentList.Arguments;
        List<ArgumentSyntax> parts = [.. slice];
        parts[0] = parts[0].WithLeadingTrivia(replaced.GetLeadingTrivia());
        parts[^1] = parts[^1].WithTrailingTrivia(replaced.GetTrailingTrivia());
        var expanded = SeparatedList(parts, slice.GetSeparators());

        var items = arguments.GetWithSeparators().ToList();
        var at = items.IndexOf(replaced);
        items.RemoveAt(at);
        items.InsertRange(at, expanded.GetWithSeparators());

        var arrayCall = invocation.WithArgumentList(invocation.ArgumentList.WithArguments(SeparatedList<ArgumentSyntax>(items)));

        // Names the rewriter qualifies are single identifiers, which bind only once parsed again.
        var bound = SemanticModel.GetSpeculativeSymbolInfo(node.SpanStart, ParseExpression(arrayCall.ToString()), SpeculativeBindingOption.BindAsExpression).Symbol;

        return bound is IMethodSymbol { Parameters: var parameters }
            && parameters.Length > index + 2
            && parameters[index] is { Type: IArrayTypeSymbol, IsParams: false }
            && parameters[index + 1].Type.SpecialType is SpecialType.System_Int32
            && parameters[index + 2].Type.SpecialType is SpecialType.System_Int32
                ? arrayCall
                : invocation;

        static bool IsArraySliceAsMemory(IMethodSymbol method)
            => (method.ReducedFrom ?? method) is
            {
                Name: "AsMemory",
                ContainingType: { Name: "MemoryExtensions", ContainingNamespace.Name: "System" },
                Parameters: [{ Type: IArrayTypeSymbol }, _, _],
            };
    }

    private bool HasInstanceMethod(ExpressionSyntax receiver, string name)
        => SemanticModel.GetTypeInfo(receiver).Type is { } receiverType
        && SemanticModel.LookupSymbols(receiver.SpanStart, receiverType, name)
            .Any(static s => s is IMethodSymbol { IsStatic: false });

    private InvocationExpressionSyntax UnwrapExtension(InvocationExpressionSyntax ies, bool changeMemoryToSpan, IMethodSymbol reducedFrom, ExpressionSyntax expression, INamedTypeSymbol? container = null)
    {
        var containingType = container ?? reducedFrom.ContainingType;

        var arguments = ies.ArgumentList.Arguments;
        var separators = arguments.GetSeparators();

        // A list broken after its opening parenthesis gives each argument a line of its own. The
        // receiver is about to become the first of them, so it wants the line the argument it
        // displaces was starting, rather than the one the parenthesis is on.
        var lineBreak = ies.ArgumentList.OpenParenToken.TrailingTrivia
            .LastOrDefault(static t => t.IsKind(SyntaxKind.EndOfLineTrivia));
        var brokenAfterOpenParen = lineBreak != default;

        var firstSeparator = brokenAfterOpenParen
            ? Token(SyntaxKind.CommaToken).WithTrailingTrivia(lineBreak)
            : Token(SyntaxKind.CommaToken).AppendSpace();
        SyntaxToken[] newSeparators = arguments.Count < 1 ? [] : [firstSeparator, .. separators];

        // The receiver becomes the first argument, so whatever separated it from the dot - a
        // line break in a chained call - would otherwise land between it and the comma which
        // now follows.
        var @as = Argument(expression.WithoutTrivia());

        // The argument the receiver displaces either keeps the line it was starting, in which
        // case the receiver takes its indentation and the comma between them takes the break, or
        // it no longer starts one, in which case indentation written to place it at the start of
        // a line only leaves a gap after the comma.
        List<ArgumentSyntax> newArguments = [.. arguments];
        if (newArguments is [var displaced, ..]
            && displaced.GetLeadingTrivia() is { Count: > 0 } leading
            && leading.All(static t => t.IsKind(SyntaxKind.WhitespaceTrivia)))
        {
            if (brokenAfterOpenParen)
            {
                @as = @as.WithLeadingTrivia(leading);
            }
            else
            {
                newArguments[0] = displaced.WithoutLeadingTrivia();
            }
        }

        var newList = SeparatedList([@as, .. newArguments], newSeparators);

        var newName = reducedFrom.Name;
        newName = changeMemoryToSpan ? ReplaceWithSpan(reducedFrom) : SyncName(newName);

        var fullyQualifiedName = $"{SyncQueryableContainer(containingType, newName) ?? FullyQualifiedName(containingType)}.{newName}";

        var es = (ies.Expression switch
        {
            MemberAccessExpressionSyntax mae => mae.ChangeIdentifier(fullyQualifiedName),
            MemberBindingExpressionSyntax mbe => mbe.ChangeIdentifier(fullyQualifiedName),
            _ => IdentifierName(Identifier(fullyQualifiedName)),
        })
            .WithLeadingTrivia(expression.GetLeadingTrivia());

        // Keeping the original parentheses keeps the shape of the list between them: the break
        // which follows the opening one and the indentation which precedes the closing one, in a
        // list written across several lines. What trails the closing one described how the call
        // sat in whatever contained it, which unwrapping has just changed, so it is dropped.
        var argumentList = ies.ArgumentList
            .WithArguments(newList)
            .WithCloseParenToken(ies.ArgumentList.CloseParenToken.WithTrailingTrivia());

        return ies
            .WithExpression(es)
            .WithArgumentList(argumentList);
    }

    private ExpressionSyntax AppendSpan(ExpressionSyntax @base)
        => yielding ? @base : MemberAccessExpression(SyntaxKind.SimpleMemberAccessExpression, @base, IdentifierName(Span));

    private bool ShouldRemoveType(ITypeSymbol symbol, bool isArgument = false)
    {
        if (symbol is IArrayTypeSymbol at)
        {
            return ShouldRemoveType(at.ElementType, isArgument);
        }

        if (symbol is not INamedTypeSymbol namedSymbol)
        {
            return false;
        }

        foreach (var @interface in GetInterfaces(namedSymbol))
        {
            if (@interface.IsIProgress || @interface is
                {
                    Name: IAsyncResult, IsGenericType: false,
                    ContainingNamespace: { Name: System, ContainingNamespace.IsGlobalNamespace: true },
                })
            {
                return !preserveProgress;
            }
        }

        return (namedSymbol.IsIProgress && !preserveProgress) || (isArgument ? namedSymbol.IsCancellationToken : namedSymbol.IsCancellationToken && !preserveCancellationToken);
    }

    private LambdaExpressionSyntax RewriteLambda(LambdaExpressionSyntax node, LambdaExpressionSyntax @base)
    {
        if (node.ExpressionBody is { } expr && ShouldRemoveArgument(expr))
        {
            @base = @base
                .WithExpressionBody(null)
                .WithBody(CreateEmptyBody());
        }

        return @base.WithModifiers(StripAsyncModifier(@base.Modifiers)).WithTriviaFrom(@base);
    }

    /// <summary>
    /// Gets a value indicating whether an awaited expression is a task held somewhere rather
    /// than one a call returns: a call has a synchronous counterpart to wait instead, a held
    /// task has nothing, so dropping its await leaves the synchronized method not waiting.
    /// </summary>
    private bool IsStoredTask(ExpressionSyntax awaited) => RemoveParentheses(awaited) switch
    {
        InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax { Expression: var receiver } } invocation
            when GetSymbol(invocation) is IMethodSymbol method && ConfiguresAwait(method) => IsStoredTask(receiver),
        IdentifierNameSyntax or MemberAccessExpressionSyntax or ElementAccessExpressionSyntax
            => GetSymbol(awaited) is not IPropertySymbol { IsStatic: true, Name: "CompletedTask" },
        _ => false,
    };

    private bool ShouldRemoveArgument(ISymbol symbol, bool isNegated = false) => symbol switch
    {
        IPropertySymbol { Name: CompletedTask, Type: INamedTypeSymbol { IsNonGenericValueTask: true, } } => true,
        IPropertySymbol { IsCancellationRequested: true } => !isNegated,
        IMethodSymbol ms =>
            IsSpecialMethod(ms) is SpecialMethod.None or SpecialMethod.Drop
                && ((ShouldRemoveType(ms.ReturnType, isArgument: true) && ms.MethodKind != MethodKind.LocalFunction
                        && ms.OriginalDefinition.ReturnType is not ITypeParameterSymbol { TypeParameterKind: TypeParameterKind.Method })
                    || (ms.ReceiverType is { } receiver && ShouldRemoveType(receiver, isArgument: true)))
                && !HasSyncMethod(ms),
        _ => ShouldRemoveType(GetReturnType(symbol), isArgument: true),
    };

    private TypeSyntax MaybeNullableType(TypeSyntax argumentTypeExpr, bool isValueType = false)
        => disableNullable && !isValueType ? argumentTypeExpr : NullableType(argumentTypeExpr);

    // The argument is taken from the rewritten node, so that what is inside it is rewritten too.
    private SyntaxNode? ReplaceObjectCreation(BaseObjectCreationExpressionSyntax node, SyntaxNode? @base)
        => @base is BaseObjectCreationExpressionSyntax visited
            && TryReplaceObjectCreation(visited, GetSymbol(node), out var replacement)
                ? replacement
                : @base;

    private void ProcessTrivia(SyntaxTriviaList syntaxTriviaList, DirectiveStack directiveStack, List<SyntaxTrivia> triviaList, Action<MemberDeclarationSyntax> process)
        => ProcessDirectives(syntaxTriviaList, directiveStack, triviaList, text =>
        {
            foreach (var m in ParseCompilationUnit(text).Members)
            {
                process(m);
            }
        });

    private void ProcessDirectives(SyntaxTriviaList syntaxTriviaList, DirectiveStack directiveStack, List<SyntaxTrivia> triviaList, Action<string> processSyncOnlyText)
    {
        // Remembers if the last #if was SYNC_ONLY
        var ifDirectives = directiveStack.Stack;

        bool InsideSyncOnlyIf() => ifDirectives.Count > 0 && ifDirectives.Peek();

        foreach (var trivia in syntaxTriviaList)
        {
            if (trivia.IsKind(SyntaxKind.IfDirectiveTrivia) && trivia.GetStructure() is IfDirectiveTriviaSyntax ifDirective)
            {
                var syncOnlyDirectiveType = GetDirectiveType(ifDirective.Condition);

                if (syncOnlyDirectiveType == SyncOnlyDirectiveType.Invalid)
                {
                    var d = ReportedDiagnostic.Create(InvalidCondition, trivia.GetLocation(), trivia.ToString());
                    diagnostics.Add(d);
                    return;
                }

                if (syncOnlyDirectiveType != SyncOnlyDirectiveType.None)
                {
                    if (directiveStack.IsSyncOnly is { } isStackSyncOnly)
                    {
                        if (isStackSyncOnly ^ (syncOnlyDirectiveType == SyncOnlyDirectiveType.SyncOnly))
                        {
                            var d = ReportedDiagnostic.Create(InvalidNesting, trivia.GetLocation(), trivia.ToString());
                            diagnostics.Add(d);
                            return;
                        }
                    }
                    else
                    {
                        directiveStack.IsSyncOnly = syncOnlyDirectiveType == SyncOnlyDirectiveType.SyncOnly;
                    }
                }

                ifDirectives.Push(syncOnlyDirectiveType != SyncOnlyDirectiveType.None);

                if (syncOnlyDirectiveType == SyncOnlyDirectiveType.None)
                {
                    triviaList.Add(trivia);
                }

                continue;
            }

            if (trivia.IsKind(SyntaxKind.ElseDirectiveTrivia))
            {
                if (!InsideSyncOnlyIf())
                {
                    triviaList.Add(trivia);
                    continue;
                }

                if (directiveStack.IsSyncOnly.HasValue)
                {
                    directiveStack.IsSyncOnly = !directiveStack.IsSyncOnly.Value;
                }

                continue;
            }

            if (trivia.IsKind(SyntaxKind.EndIfDirectiveTrivia))
            {
                if (ifDirectives.Count == 0 || !ifDirectives.Pop())
                {
                    triviaList.Add(trivia);
                }

                if (ifDirectives.Count == 0)
                {
                    directiveStack.IsSyncOnly = null;
                }

                continue;
            }

            if (trivia.IsKind(SyntaxKind.ElifDirectiveTrivia))
            {
                if (!InsideSyncOnlyIf())
                {
                    triviaList.Add(trivia);
                }
                else
                {
                    var d = ReportedDiagnostic.Create(InvalidElif, trivia.GetLocation(), trivia.ToString());
                    diagnostics.Add(d);
                    return;
                }

                continue;
            }

            if (trivia.IsKind(SyntaxKind.DisabledTextTrivia) && directiveStack.IsSyncOnly == true)
            {
                processSyncOnlyText(trivia.ToString());
                continue;
            }

            triviaList.Add(trivia);
        }
    }

    private ExtraNodeInfo ProcessTrivia(SyntaxTriviaList syntaxTriviaList, DirectiveStack directiveStack)
    {
        var statements = new List<StatementSyntax>();
        var triviaList = new List<SyntaxTrivia>();

        ProcessTrivia(syntaxTriviaList, directiveStack, triviaList, (m) =>
        {
            if (m is not GlobalStatementSyntax gs)
            {
                return;
            }

            var statement = gs.Statement;
            if (triviaList.Count > 0)
            {
                triviaList.AddRange([.. statement.GetLeadingTrivia()]);
                statement = statement.WithLeadingTrivia(triviaList);
                triviaList.Clear();
            }

            // Cannot Visit(gs.Statement) because the parsed syntax node is not within the syntax tree.
            statements.Add(statement);
        });

        return new(List(statements), triviaList);
    }

    private SyncOnlyAttributeContext ProcessSyncOnlyAttributes(SyntaxTriviaList syntaxTriviaList, DirectiveStack directiveStack)
    {
        var attributes = new List<AttributeListSyntax>();
        var triviaList = new List<SyntaxTrivia>();

        ProcessTrivia(syntaxTriviaList, directiveStack, triviaList, (m) =>
        {
            if (m is not IncompleteMemberSyntax ims)
            {
                return;
            }

            foreach (var o in ims.AttributeLists)
            {
                attributes.Add(o);
            }
        });

        return new(List(attributes), triviaList);
    }

    private bool IsEnumeratorCancellationAttribute(AttributeSyntax attributeSyntax)
    {
        var type = GetSymbol(attributeSyntax)?.ContainingType;
        return type?.IsEnumeratorCancellationAttribute == true;
    }

    private bool CanDropDeclaration(LocalDeclarationStatementSyntax local)
    {
        var symbol = GetSymbol(local.Declaration.Type);

        if (symbol is not null && ShouldRemoveArgument(symbol))
        {
            return true;
        }

        // All variables should have be removed for this declaration to be dropped.
        foreach (var variable in local.Declaration.Variables)
        {
            if (!RemoveDeclarator(variable))
            {
                return false;
            }
        }

        return true;
    }

    private SyntaxList<StatementSyntax> Process(
        SyntaxList<StatementSyntax> originalStatements,
        SyntaxList<StatementSyntax> rewrittenStatements,
        DirectiveStack directiveStack)
    {
        Debug.Assert(
            originalStatements.Count == rewrittenStatements.Count,
            "Statement visitors must rewrite each statement into exactly one statement.");

        var newStatements = new List<StatementSyntax>();
        var removeRemaining = false;

        for (var i = 0; i < originalStatements.Count && i < rewrittenStatements.Count; ++i)
        {
            var statement = originalStatements[i];
            var rewritten = rewrittenStatements[i];

            var (syncOnlyStatements, leadingTrivia) = ProcessTrivia(statement.GetLeadingTrivia(), directiveStack);

            var dropOriginal = removeRemaining;

            if (!dropOriginal && CanDropStatement(statement))
            {
                if (statement is ReturnStatementSyntax)
                {
                    removeRemaining = true;
                }

                dropOriginal = true;
            }

            if ((CanDropEmptyStatement(rewritten) && !ContainsInteriorDirective(statement)) || directiveStack.IsSyncOnly == false)
            {
                dropOriginal = true;
            }

            AddSyncOnlyStatements(newStatements, syncOnlyStatements, dropOriginal ? leadingTrivia : []);

            if (directiveStack.IsSyncOnly != false
                && DropsReturnKeyword(statement)
                && rewritten is ReturnStatementSyntax { Expression: InvocationExpressionSyntax invocation })
            {
                newStatements.Add(ExpressionStatement(invocation).WithTriviaFrom(rewritten));
            }
            else if (!dropOriginal)
            {
                if (i == originalStatements.Count - 1)
                {
                    rewritten = UnwrapTrailingReturn(statement, rewritten);
                }

                newStatements.Add(rewritten.WithLeadingTrivia(leadingTrivia));
            }
            else if (leadingTrivia.Any(st => st.IsKind(SyntaxKind.IfDirectiveTrivia)))
            {
                newStatements.Add(EmptyStatement().WithSemicolonToken(MissingToken(SyntaxKind.SemicolonToken)).WithLeadingTrivia(leadingTrivia));
            }

            // A cancellation check in a loop's condition becomes true in the synchronized version,
            // so unless something else leaves the loop it now runs forever, and whatever follows it
            // can't be reached.
            if (!dropOriginal
                && statement is WhileStatementSyntax loop
                && rewritten is WhileStatementSyntax { Statement: var body }
                && ChecksIfNegatedIsCancellationRequested(loop.Condition))
            {
                var exits = new LoopExitWalker(MethodsWhichNeverReturn(loop.Statement));
                exits.Visit(body);

                if (!exits.Breaks && !exits.Jumps && !exits.LeavesMethod && !exits.LeavesOuterStatement)
                {
                    diagnostics.Add(ReportedDiagnostic.Create(EndlessLoop, loop.WhileKeyword.GetLocation(), loop.Condition.ToString()));
                }

                removeRemaining |= !exits.Breaks && !exits.Jumps
                    && !originalStatements.Skip(i + 1).OfType<LabeledStatementSyntax>().Any();
            }
        }

        return List(newStatements);
    }

    private HashSet<string> MethodsWhichNeverReturn(SyntaxNode node)
        => [
            .. node.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Select(GetSymbol)
            .OfType<IMethodSymbol>()
            .Where(static m => m.GetAttributes().Any(static a => a.AttributeClass is { Name: "DoesNotReturnAttribute" }))
            .Select(static m => m.Name),
        ];

    /// <summary>
    /// Checks whether the <c>return</c> keyword must be dropped: <c>return InvocationAsync();</c>
    /// in a method returning a bare <see cref="Task"/> or <see cref="ValueTask"/> has no value
    /// to return in the synchronized version.
    /// </summary>
    private bool DropsReturnKeyword(StatementSyntax statement)
        => statement is ReturnStatementSyntax { Expression: InvocationExpressionSyntax, Parent: BlockSyntax { Parent: MethodDeclarationSyntax method } }
        && SemanticModel.GetTypeInfo(method.ReturnType).Type is INamedTypeSymbol { IsNonGenericTaskOrValueTask: true };

    private bool RemoveDeclarator(VariableDeclaratorSyntax variable)
        => variable.Initializer is { Value: { } value } && ShouldRemoveArgument(value);

    private bool CanDropStatement(StatementSyntax statement) => statement switch
    {
        IfStatementSyntax @if => ShouldRemoveArgument(@if.Condition),
        ExpressionStatementSyntax { Expression: InvocationExpressionSyntax ies } when GetSymbol(ies) is IMethodSymbol { IsTaskExtension: true } => true, // Standalone .ConfigureAwait() statement
        ExpressionStatementSyntax e => ShouldRemoveArgument(e.Expression),
        LocalDeclarationStatementSyntax l => CanDropDeclaration(l),
        ReturnStatementSyntax { Parent.Parent: MethodDeclarationSyntax, Expression: { } re } => ShouldRemoveArgument(re),
        _ => false,
    };

    private bool ChecksIfNegatedIsCancellationRequested(ExpressionSyntax condition)
        => !preserveCancellationToken && RemoveParentheses(condition) is PrefixUnaryExpressionSyntax { OperatorToken.RawKind: (int)SyntaxKind.ExclamationToken } pe
        && RemoveParentheses(pe.Operand) is MemberAccessExpressionSyntax { Name.Identifier.ValueText: IsCancellationRequested } mae
        && GetSymbol(mae) is { ContainingType.IsCancellationToken: true };

    private bool HasSymbolAndShouldBeRemoved(ExpressionSyntax expr, bool isNegated = false)
        => GetSymbol(expr) is ISymbol symbol && ShouldRemoveArgument(symbol, isNegated);

    private bool DropInvocation(InvocationExpressionSyntax invocation)
    {
        var expression = invocation.Expression;

        if (EndsWithAsync(expression))
        {
            return false;
        }

        if (GetSymbol(expression) is not ISymbol symbol)
        {
            return false;
        }

        if (symbol is IMethodSymbol methodSymbol)
        {
            if (expression is MemberAccessExpressionSyntax memberAccessExpression
            && methodSymbol.IsTaskExtension && memberAccessExpression.Expression is InvocationExpressionSyntax childInvocation)
            {
                return DropInvocation(childInvocation);
            }

            if (methodSymbol is { IsAsTask: true })
            {
                return false;
            }
        }

        IParameterSymbol? GetParameter(ISymbol symbol, InvocationExpressionSyntax node) => symbol switch
        {
            IParameterSymbol ps => ps,
            IMethodSymbol { MethodKind: MethodKind.DelegateInvoke or MethodKind.Ordinary }
                => node.Expression switch
                {
                    MemberAccessExpressionSyntax { Expression: InvocationExpressionSyntax mae }
                        when GetSymbol(mae.Expression) is { } parentSymbol
                        => GetParameter(parentSymbol, mae),
                    MemberAccessExpressionSyntax mae
                        when GetSymbol(mae.Expression) is IParameterSymbol ps
                        => ps,
                    InvocationExpressionSyntax parentIes
                        when GetSymbol(parentIes.Expression) is { } parentSymbol
                        => GetParameter(parentSymbol, parentIes),
                    _ => null,
                },
            _ => null,
        };

        // Ensure that if a parameter is called, which hasn't been removed, invocation isn't dropped.
        return (GetParameter(symbol, invocation) is not IParameterSymbol ps || removedParameters.Contains(ps)) && HasSymbolAndShouldBeRemoved(invocation);
    }

    private bool ShouldRemoveArrowExpression(ArrowExpressionClauseSyntax? arrowNullable)
        => arrowNullable is { } arrow && ShouldRemoveArgument(arrow.Expression);

    [System.Diagnostics.CodeAnalysis.SuppressMessage("Style", "IDE0072:Add missing cases", Justification = "https://github.com/dotnet/roslyn/issues/50983")]
    private StatementSyntax? ExpressionToStatement(ExpressionSyntax result)
    {
        // Conditional expression to if statement
        if (result is ConditionalExpressionSyntax conditionalExpression)
        {
            var condition = conditionalExpression.Condition.WithoutTrailingTrivia();

            var syntax = (ExpressionToStatement(conditionalExpression.WhenTrue), ExpressionToStatement(conditionalExpression.WhenFalse)) switch
            {
                (null, null) => null,
                (null, { } elseStatement) => IfStatement(PrefixUnaryExpression(SyntaxKind.LogicalNotExpression, condition), elseStatement),
                ({ } statement, null) => IfStatement(condition, statement),
                ({ } statement, { } elseStatement) => IfStatement(condition, statement, ElseClause(elseStatement).WithElseKeyword(Token(SyntaxKind.ElseKeyword).PrependSpace().AppendSpace())),
            };

            return syntax?
                .WithIfKeyword(syntax.IfKeyword.AppendSpace())
                .WithCloseParenToken(syntax.CloseParenToken.AppendSpace());
        }

        return ShouldRemoveArgument(result)
            ? null
            : (StatementSyntax)ExpressionStatement((ExpressionSyntax)Visit(result).WithoutTrivia());
    }

    private bool ShouldRemoveArgument(ExpressionSyntax expr)
        => ShouldRemoveArgument(expr, new());

    private bool ShouldRemoveArgument(ExpressionSyntax expr, RemoveArgumentContext context) => expr switch
    {
        ElementAccessExpressionSyntax ee => ShouldRemoveArgument(ee.Expression, context),
        BinaryExpressionSyntax be when be.IsKind(SyntaxKind.CoalesceExpression) => ShouldRemoveArgument(be.Left, context) && ShouldRemoveArgument(be.Right, context),
        BinaryExpressionSyntax be => ShouldRemoveArgument(be.Left, context) || ShouldRemoveArgument(be.Right, context),
        CastExpressionSyntax ce => HasSymbolAndShouldBeRemoved(expr) || ShouldRemoveArgument(ce.Expression, context),
        ParenthesizedExpressionSyntax pe => ShouldRemoveArgument(pe.Expression, context),
        IdentifierNameSyntax id => !id.Identifier.ValueText.EndsWithAsync() && HasSymbolAndShouldBeRemoved(id, context.IsNegated),
        InvocationExpressionSyntax ie => DropInvocation(ie),
        ConditionalExpressionSyntax ce => ShouldRemoveArgument(ce.WhenTrue, context) && ShouldRemoveArgument(ce.WhenFalse, context),
        MemberAccessExpressionSyntax mae => ShouldRemoveArgument(mae.Name, context),
        PostfixUnaryExpressionSyntax pue => ShouldRemoveArgument(pue.Operand, context),
        PrefixUnaryExpressionSyntax pue => ProcessUnaryExpression(pue, context),
        ObjectCreationExpressionSyntax oe => ShouldRemoveArgument(oe.Type, context) || ShouldRemoveObjectCreation(oe),
        ImplicitObjectCreationExpressionSyntax oe => ShouldRemoveObjectCreation(oe),
        ConditionalAccessExpressionSyntax cae => ShouldRemoveArgument(cae.Expression, context),
        AwaitExpressionSyntax ae => ShouldRemoveArgument(ae.Expression, context),
        AssignmentExpressionSyntax ae => ShouldRemoveArgument(ae.Right, context),
        GenericNameSyntax gn => HasSymbolAndShouldBeRemoved(gn),
        LiteralExpressionSyntax le => ShouldRemoveLiteral(le),
        _ => false,
    };

    private bool ProcessUnaryExpression(PrefixUnaryExpressionSyntax pue, RemoveArgumentContext context)
    {
        if (pue.OperatorToken.IsKind(SyntaxKind.ExclamationToken))
        {
            context = context with { IsNegated = !context.IsNegated };
        }

        return ShouldRemoveArgument(pue.Operand, context);
    }

    private bool ShouldRemoveLiteral(LiteralExpressionSyntax literalExpression)
        => literalExpression.Token.IsKind(SyntaxKind.DefaultKeyword)
           && SemanticModel.GetTypeInfo(literalExpression).Type is INamedTypeSymbol { IsNonGenericValueTask: true };

    private bool ShouldRemoveObjectCreation(BaseObjectCreationExpressionSyntax oe)
        => GetSymbol(oe) is IMethodSymbol { ReceiverType: INamedTypeSymbol { IsNonGenericValueTask: true } };

    /// <summary>
    /// Keeps track of nested directives.
    /// </summary>
    private sealed class DirectiveStack()
    {
        /// <summary>
        /// Gets stack values of directive symbols. If SYNC_ONLY or !SYNC_ONLY were the last directive
        /// true is stored, otherwise false.
        /// </summary>
        public Stack<bool> Stack { get; } = new();

        /// <summary>
        /// Gets or sets value indicating whether stack is SYNC_ONLY (true) or !SYNC_ONLY (false).
        /// </summary>
        public bool? IsSyncOnly { get; set; }
    }

    private sealed record SyncOnlyAttributeContext(SyntaxList<AttributeListSyntax> Attributes, IList<SyntaxTrivia> LeadingTrivia);

    private sealed record ExtraNodeInfo(SyntaxList<StatementSyntax> AdditionalStatements, IList<SyntaxTrivia> LeadingTrivia);

    private sealed record ExtensionExprSymbol(InvocationExpressionSyntax InvocationExpression, ITypeSymbol ReturnType);

    private sealed record RemoveArgumentContext(bool IsNegated = false);
}
